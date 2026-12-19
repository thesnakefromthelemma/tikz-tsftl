{-# LANGUAGE Haskell2010
  , BangPatterns
  , GADTSyntax
  , InstanceSigs
  , LambdaCase
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | 'Color' etc. -}
module TikZ.Color
  ( -- * 'Color'
    Color
      ( Color
      , rVal
      , gVal
      , bVal
      )
    -- * Blending
  , wMix
  , uMix
    -- * Spectrum
  , spec
  ) where


-- + Imports
-- ++ From base:

import GHC.Float
  ( int2Double
  , roundDouble
  )


-- * 'Color'
  
{- | 8-bit RGB colors -}
data Color where  
    Color :: {
        rVal :: {-# UNPACK #-} !Int {- ^ R -} ,
        gVal :: {-# UNPACK #-} !Int {- ^ G -} ,
        bVal :: {-# UNPACK #-} !Int {- ^ B -} } ->
        Color  

{- | Displayes as inline-TikZ (\(255\)-normalized) RGB color -}
instance Show Color where
    {-# INLINE show #-}
    show :: Color -> String
    show = \ (Color r g b) ->
        "{rgb,255:red," <> show r <> ";green," <> show g <> ";blue," <> show b <> "}"


-- ** Blending

{- | Weighted \(2.2\)nd-power mean blending -}
{-# INLINE wMix #-}
wMix :: [(Color, Double)] -> Color
wMix = \ scw -> foldr (\ (Color r g b, w) k !tr !tg !tb ->
    k
      ( tr + w * (int2Double r / 255) ** 2.2 )
      ( tg + w * (int2Double g / 255) ** 2.2 )
      ( tb + w * (int2Double b / 255) ** 2.2 )
  ) (\ tr tg tb -> Color
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tr )
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tg )
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tb )
  ) scw 0 0 0   

{- | Uniform \(2.2\)nd-power mean blending -}
{-# INLINE uMix #-}
uMix :: [Color] -> Maybe Color
uMix = \ sc -> foldr (\ (Color r g b) k !n !tr !tg !tb ->
    k
      ( n + 1 )
      ( tr + (int2Double r / 255) ** 2.2 )
      ( tg + (int2Double g / 255) ** 2.2 )
      ( tb + (int2Double b / 255) ** 2.2 )
  ) (\cases
    0 _  _  _  -> Nothing
    n tr tg tb -> Just $ Color
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tr / n )
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tg / n )
      ( roundDouble . (255 *) . (** (1 / 2.2)) $ tb / n )
  ) sc 0 0 0 0


-- * Spectrum

{- | (Co)sine-weighted tripartite rainbow -}
{-# INLINE spec #-}
spec :: Double -> Color
spec = \ t -> case (0 <= t && t < 1/3, 1/3 <= t && t < 2/3, 2/3 <= t && t <= 1) of
    (True , False, False) -> let !u = (3 * t - 0) * pi / 2 in
        Color
          ( roundDouble $ 255 * cos u )
          ( roundDouble $ 255 * sin u )
          ( 0 )
    (False, True , False) -> let !u = (3 * t - 1) * pi / 2 in
        Color
          ( 0 )
          ( roundDouble $ 255 * cos u )
          ( roundDouble $ 255 * sin u )
    (False, False, True ) -> let !u = (3 * t - 2) * pi / 2 in
        Color
          ( roundDouble $ 255 * sin u )
          ( 0 )
          ( roundDouble $ 255 * cos u )
    _                     -> error "'spec' received argument outside [0,1]."
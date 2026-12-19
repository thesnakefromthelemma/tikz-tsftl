{-# LANGUAGE Haskell2010
  , DerivingStrategies
  , GADTSyntax
  , GeneralizedNewtypeDeriving
  , InstanceSigs
  , LambdaCase
  , PatternSynonyms
  , StandaloneDeriving
#-}

{-# OPTIONS_GHC -Wall -Werror #-}

{- | TikZ AST (aspirationally) -}
module TikZ.AST
  ( -- * Parameters
    -- ** File formats
    -- *** File formats
    Fmt
      ( EMF
      , GIF
      , JPEG
      , PNG
      , SVG
      , TIFF
      , WebP
      )
    -- ** Measures
    -- *** Scaled pt
  , Sp
      ( Sp )
  , (*!)
  , redSp
    -- *** pt
  , Pt
  , pattern Pt
  , pt2Sp
    -- *** DPI
  , DPI
  , pattern DPI
    -- ** Orthographic
    -- *** Font Size
  , FontSize
  , pattern FontSize
    -- *** Font Skip
  , FontSkip
  , pattern FontSkip
    -- ***  Font type
  , FontType
      ( Spectral )
    -- *** Font weight
  , FontWeight
      ( Md
      , BF
      )
    -- *** Font shape
  , FontShape
      ( Up
      , It
      , SC
      )
    -- *** Font
  , Font
      ( Font )
    -- ** Geometric
    -- *** Line width
  , LineWidth
  , pattern LineWidth
    -- * Text
    -- ** Text
  , Label
      ( Label )
    -- * Figures
    -- ** Point
  , Point
      ( Point
      , pi0
      , pi1
      )
    -- ** Path
  , PathEnd
      ( Cut
      , Cyc
      )
  , Path
      ( Nil
      , Con
      )
  , pathFromList
    -- * AST
    -- ** Clause
  , TikZDec
      ( NodeDec
      , PathEdgeDec
      , PathFillDec
      )
    -- ** Sentence
  , TikZ
      ( TikZ )
    -- ** Diagram
  , TikZPic
      ( Inline
      , Standalone
      )
  ) where


-- + Imports

-- ++ Internal

import TikZ.Color
  ( Color )


-- * Parameters

-- ** File formats

-- *** File formats

{- | File formats -}
data Fmt where
    EMF, GIF, JPEG, PNG, SVG, TIFF, WebP :: Fmt

instance Show Fmt where
    {-# INLINE show #-}
    show :: Fmt -> String
    show = \case
        EMF  -> ".emf"
        GIF  -> ".gif"
        JPEG -> ".jpeg"
        PNG  -> ".png"
        SVG  -> ".svg"
        TIFF -> ".tiff"
        WebP -> ".webp"


-- ** Measures

-- *** Scaled pt

{- | Scaled pt -}
newtype Sp where
    Sp :: Int -> Sp

deriving newtype instance Eq Sp
deriving newtype instance Ord Sp

instance Semigroup Sp where
    {-# INLINE (<>) #-}
    (<>) :: Sp -> Sp -> Sp
    (<>) = \ (Sp x0) (Sp x1) ->
        Sp (x0 + x1)
        
instance Monoid Sp where
    {-# INLINE mempty #-}
    mempty :: Sp
    mempty = Sp 0

instance Show Sp where
    {-# INLINE show #-}
    show :: Sp -> String
    show = \ (Sp x) ->
        show x <> "sp"

{- | sp dilation -}
infixl 7 *!
{-# INLINE (*!) #-}
(*!) :: Sp -> Int -> Sp
(*!) = \ (Sp x) n ->
    Sp (x * n)  

{- | sp reduction -}
{-# INLINE redSp #-}
redSp :: Sp -> Int -> Sp
redSp =  \ (Sp x) n ->
    Sp (x `quot` n)

-- *** pt

{- | pt -}
type Pt = Int
pattern Pt :: Int -> Pt
pattern Pt x = x
{-# COMPLETE Pt #-}

{- | pt to sp conversion -}
{-# INLINE pt2Sp #-}
pt2Sp :: Pt -> Sp
pt2Sp  = \ (Pt x) ->
    Sp (65536 * x)

-- *** DPI

{- | DPI -}
type DPI = Int
pattern DPI :: Int -> DPI
pattern DPI r = r
{-# COMPLETE DPI #-}


-- ** Geometric

-- *** Line width

{- | Drawn width in sp -}
type LineWidth = Sp
pattern LineWidth :: Sp -> LineWidth
pattern LineWidth w = w
{-# COMPLETE LineWidth #-}


-- ** Orthographic

-- *** Font size

{- | Font size in sp -}
type FontSize = Sp
pattern FontSize :: Sp -> FontSize
pattern FontSize fs = fs
{-# COMPLETE FontSize #-}

-- *** Font skip

{- | Font skip size in sp -}
type FontSkip = Sp
pattern FontSkip :: Sp -> FontSkip
pattern FontSkip ss = ss
{-# COMPLETE FontSkip #-}

-- *** Font type

{- | Font type\;
    if extending, update preamble in @'Show' \@'TikZPic'@
-}
data FontType where
    Spectral :: FontType

instance Show FontType where
    {-# INLINE show #-}
    show :: FontType -> String
    show = \case
        Spectral -> "Spectral-TLF"

-- *** Font weight
    
{- | Font weight -}     
data FontWeight where 
    Md, BF :: FontWeight
          
instance Show FontWeight where
    {-# INLINE show #-}
    show :: FontWeight -> String
    show = \case   
        Md -> "\\mdseries"   
        BF -> "\\bfseries"

-- *** Font shape

{- | Font italicization/small casing -}
data FontShape where
    Up, It, SC :: FontShape

instance Show FontShape where
    {-# INLINE show #-}
    show :: FontShape -> String
    show = \case
        Up -> "\\upshape"
        It -> "\\itshape"
        SC -> "\\scshape"

-- *** Font

{- | Font -}
data Font where
    Font ::
        {-# UNPACK #-} !FontSize ->
        {-# UNPACK #-} !FontSkip ->
        {-# UNPACK #-} !FontType ->
        {-# UNPACK #-} !FontWeight ->
        {-# UNPACK #-} !FontShape ->
        Font

instance Show Font where
    {-# INLINE show #-}
    show :: Font -> String
    show = \ (Font fs ss f w s) ->
        "\\fontsize{" <> show fs <> "}{" <> show ss <> "}\\fontfamily{" <> show f <> "}" <> show w <> show s <> "\\selectfont"


-- * Text

-- ** Text

{- | Label text -}
newtype Label where
    Label :: String -> Label

deriving newtype instance Semigroup Label
deriving newtype instance Monoid Label

instance Show Label where
    {-# INLINE show #-}
    show :: Label -> String
    show = \ (Label l) -> l


-- * Figures

-- ** Point

{- | Diagrammatic point\;
    Our \(x\)-axis grows downward, and our \(y\)-axis rightward.
-}
data Point where
    Point :: {
        pi0 :: {-# UNPACK #-} !Sp ,
        pi1 :: {-# UNPACK #-} !Sp } ->
        Point   
    
instance Show Point where
    {-# INLINE show #-}
    show :: Point -> String
    show = \ (Point (Sp x0) (Sp x1)) ->
        "(" <> show x1 <> "," <> show x0 <> ")"


-- ** Path

{- | Path termination mode -}
data PathEnd where
    Cut, Cyc :: PathEnd

{- | Diagrammatic path -}
infixr 5 `Con`
data Path where
    Nil ::
        {-# UNPACK #-} !PathEnd ->
        Path
    Con ::
        {-# UNPACK #-} !Point ->
        !Path ->
        Path

instance Show Path where
    {- {-# INLINE show #-} -- recursive, so pointless! -}
    show :: Path -> String
    show = \case
        Nil Cut         -> ""   
        Nil Cyc         -> ""
        Con p (Nil Cut) -> show p
        Con p (Nil Cyc) -> show p <> "--" <> "cycle"
        Con p sp'       -> show p <> "--" <> show sp'

{- | 'Data.List.List'-to-path conversion -}
{-# INLINE pathFromList #-}
pathFromList :: [Point] -> PathEnd -> Path
pathFromList = \ sp e -> foldr Con (Nil e) sp


-- * AST

-- ** Clause

{- | TikZ declaration -}
data TikZDec where
    NodeDec ::
        {-# UNPACK #-} !Point ->
        !Label ->
        {-# UNPACK #-} !Font ->
        {-# UNPACK #-} !Color ->
        TikZDec
    PathEdgeDec ::
        !Path ->
        {-# UNPACK #-} !LineWidth ->
        {-# UNPACK #-} !Color ->
        TikZDec
    PathFillDec ::
        !Path ->
        {-# UNPACK #-} !Color ->
        TikZDec

instance Show TikZDec where
    {-# INLINE show #-}
    show :: TikZDec -> String
    show = \case
        NodeDec p l f c ->
            "\\node[font=" <> show f <> ",color=" <> show c <> "]at" <> show p <> "{" <> show l <> "};\n"
        PathEdgeDec sp w c ->
            "\\draw[line width=" <> show w <> ",color=" <> show c <> "]" <> show sp <> ";\n"
        PathFillDec sp c ->
            "\\fill[color=" <> show c <> "]" <> show sp <> ";\n"


-- ** Sentence

{- | TikZ declaration group -}
newtype TikZ where
    TikZ :: [TikZDec] -> TikZ

deriving newtype instance Semigroup TikZ
deriving newtype instance Monoid TikZ

instance Show TikZ where
    {-# INLINE show #-}
    show :: TikZ -> String
    show = \ (TikZ sd) ->
        mconcat $ fmap show sd


-- ** Diagram

{- | TikZ diagram -}
data TikZPic where
    Inline ::
        TikZ ->
        TikZPic
    Standalone ::
        {-# UNPACK #-} !Fmt ->
        {-# UNPACK #-} !DPI ->
        TikZ ->
        TikZPic

instance Show TikZPic where
    {-# INLINE show #-}
    show :: TikZPic-> String
    show = \case
        Inline sd -> mconcat
          [ "\\begin{tikzpicture}[x=1sp,y=-1sp]\n"
          , show sd
          , "\\end{tikzpicture}\n" ]
        Standalone e r sd -> mconcat
          [ "\\documentclass[tikz,convert={outext=" <> show e <> ",density=" <> show r <> "}]{standalone}\n"
          , "\\usepackage[T1]{fontenc}\n"
          , "\\usepackage{spectral}\n"  
          , "\\begin{document}\n"
          , "\\begin{tikzpicture}[x=1sp,y=-1sp]\n"
          , show sd
          , "\\end{tikzpicture}\n"
          , "\\end{document}\n" ]

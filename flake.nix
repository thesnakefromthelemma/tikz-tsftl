{
  description = ''
    tikz-tsftl:
    Haskell TikZ interface for personal diagram generation use
  '';

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "x86_64-darwin"
        "aarch64-linux"
        "aarch64-darwin"
        "i686-linux"
      ];

      ghcVersion = "914";

      devShellOf = system:
        let
          pkgs = import nixpkgs { inherit system; };
          hask = pkgs.haskell.packages."ghc${ghcVersion}";
          llvm = pkgs.llvmPackages_20;
        in
          {
            default = pkgs.mkShell {
              buildInputs = [
                pkgs.cabal-install
                hask.ghc
                llvm.llvm
                llvm.clang
              ];
            };
          };
    in {
      devShells = nixpkgs.lib.genAttrs systems devShellOf;
    };
}
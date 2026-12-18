{ inputs, ... }:
{
  imports = [
    inputs.treefmt-nix.flakeModule
  ];
  perSystem =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    {
      treefmt = {
        programs.nixfmt.enable = true;
        programs.cabal-fmt.enable = true;
        programs.fourmolu.enable = true;
        programs.fourmolu.package = pkgs.haskell.packages.ghc912.fourmolu;
        programs.hlint.enable = true;
        programs.hlint.package = pkgs.haskell.packages.ghc912.hlint;
      };
    };
}

{ pkgs ? import <nixpkgs> {} }:
pkgs.mkShell {
  packages = with pkgs; [
    ghc
    cabal-install
    haskell-language-server
    haskellPackages.hoogle
  ];

  shellHook = ''
    echo ":set prompt \"λ :: \"" > ~/.ghci
  '';
}

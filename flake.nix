{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    nixpkgs-old.url = "github:NixOS/nixpkgs/nixos-21.05";
    flake-utils = {
      url = "github:numtide/flake-utils";
      inputs.systems.url = "github:nix-systems/x86_64-linux";
    };
  };
  outputs =
    {
      nixpkgs,
      nixpkgs-old,
      flake-utils,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        config = {
          inherit system;
        };
        pkgs = import nixpkgs config;
        pkgs-old = import nixpkgs-old config;
      in
      {
        devShells.default = pkgs.mkShell {
          preferLocalBuild = true;
          allowSubstitutes = false;

          name = "fp";

          packages =
            (with pkgs; [
              stack
              hlint

              # fourmolu
              # ormolu
              # stylish-haskell
            ])
            ++ (with pkgs-old.haskellPackages; [
              haskell-language-server
              tasty-discover
            ]);

          env = {
            NIX_PATH = "nixpkgs=flake:${nixpkgs-old}";
          };
        };
      }
    );
}

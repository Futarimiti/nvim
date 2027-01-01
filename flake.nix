{
  description = "My neovim flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
    neovim-nightly-overlay.url = "github:nix-community/neovim-nightly-overlay";
    wrappers.url = "github:BirdeeHub/nix-wrapper-modules";
    tree-sitter-atob = {
      url = "github:Futarimiti/tree-sitter-atob";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    cf = {
      url = "github:Futarimiti/comma-first";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { nixpkgs, flake-parts, ... }@inputs:
    flake-parts.lib.mkFlake { inherit inputs; } (import ./nix);

  nixConfig = {
    extra-substituters = [
      "https://nix-community.cachix.org"
      "https://futarimiti.cachix.org"
    ];
    extra-trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "futarimiti.cachix.org-1:IGMsvnbRz4LniUy06SNfCVJfLxt6rV3c33//Fb75/2g="
    ];
  };
}

_: {
  perSystem = { pkgs, ... }: {
    devShells.default = pkgs.mkShell {
      packages = with pkgs; [
        just
        python3
        cachix
      ];
    };
  };
}

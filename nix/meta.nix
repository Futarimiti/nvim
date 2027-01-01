{ inputs, ... }: {
  systems = [
    "x86_64-linux"
    # "aarch64-linux"
    # "x86_64-darwin"
    "aarch64-darwin"
  ];

  perSystem = { system, ... }: {
    _module.args = {
      pkgs = import inputs.nixpkgs {
        inherit system;
        # vimPlugins that lack license are automatically marked unfree
        # (even when they are actually not)
        # must allow unfree for successful evaluation
        config.allowUnfreePredicate = pkg: pkg.passthru.vimPlugin;
        overlays = [
          inputs.tree-sitter-atob.overlays.${system}.default
          inputs.cf.overlays.default
        ];
      };
    };
  };

  _module.args.root = ../.;
}

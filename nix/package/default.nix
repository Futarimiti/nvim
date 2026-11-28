{ root, inputs, ... }: {
  perSystem = { pkgs, system, ... }: {
    packages.default = inputs.wrappers.wrappers.neovim.wrap (
      {
        config,
        options,
        ...
      }:
      {
        _module.args = { inherit root; };
        imports = [
          ./specs
          ./hosts.nix
          ./settings.nix
        ];
        inherit pkgs;
        package = inputs.neovim-nightly-overlay.packages.${system}.neovim;
        specMods.options.runtimePkgs = options.runtimePkgs;
        runtimePkgs = config.specCollect (acc: v: acc ++ (v.runtimePkgs or [ ])) [ ];
      }
    );
  };
}

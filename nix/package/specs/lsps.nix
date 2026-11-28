{ pkgs, ... }:
{
  config.specs.lsps = {
    data = null;
    runtimePkgs = with pkgs; [
      lua-language-server
      ruff
      basedpyright
      nixd
    ];
  };
}

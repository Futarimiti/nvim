{ pkgs, ... }:
{
  config.specs.lsps = {
    data = null;
    extraPackages = with pkgs; [
      lua-language-server
      ruff
      basedpyright
      nixd
    ];
  };
}

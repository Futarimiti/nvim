{ pkgs, ... }:
{
  config.specs.runtime-deps = {
    data = null;
    runtimePkgs = with pkgs; [
      autojump # :J
      ripgrep # :grep
    ];
  };
}

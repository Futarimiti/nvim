{ pkgs, ... }:
{
  config.specs.formatters = {
    data = null;
    runtimePkgs = with pkgs; [
      stylish-haskell
      haskellPackages.cabal-fmt
      stylua
      astyle
      yamlfmt
      rustfmt
      nixfmt
      python312Packages.autopep8
      python312Packages.sqlparse # sqlformat
      typstyle
      js-beautify
      comma-first
    ];
  };
}

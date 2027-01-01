lua vim.treesitter.start()
setlocal foldmethod=expr
setlocal foldexpr=v:lua.vim.treesitter.foldexpr()

call assert_true(executable('cf'))
setlocal formatprg=cf

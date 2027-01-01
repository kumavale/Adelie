" Register the language server of Adelie to the plugins that support it
" URL: https://github.com/kumavale/Adelie

if exists('g:loaded_adelie')
  finish
endif
let g:loaded_adelie = 1

augroup adelie_language_server
  autocmd!
  " https://github.com/prabirshrestha/vim-lsp
  autocmd User lsp_setup call adelie#lsp#register_to_vim_lsp()
  " https://github.com/yegappan/lsp
  autocmd User LspSetup call adelie#lsp#register_to_lsp()
augroup END

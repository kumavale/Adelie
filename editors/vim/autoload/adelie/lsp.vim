" Settings of the language server for the plugins
" URL: https://github.com/kumavale/Adelie

" The command to start the language server. It is empty if the compiler is not found
function! adelie#lsp#command() abort
  let l:command = adelie#find_command()
  return empty(l:command) ? [] : [l:command, 'lsp']
endfunction

function! s:is_enabled() abort
  return get(g:, 'adelie_language_server', 1)
endfunction

" https://github.com/prabirshrestha/vim-lsp does not start the server if the command is empty
function! adelie#lsp#register_to_vim_lsp() abort
  if s:is_enabled()
    call lsp#register_server({
          \ 'name': 'adelie',
          \ 'cmd': {_ -> adelie#lsp#command()},
          \ 'allowlist': ['adelie'],
          \ })
  endif
endfunction

" https://github.com/yegappan/lsp shows an error if the command does not exist
function! adelie#lsp#register_to_lsp() abort
  let l:command = adelie#lsp#command()
  if s:is_enabled() && !empty(l:command)
    call LspAddServer([{
          \ 'name': 'adelie',
          \ 'filetype': ['adelie'],
          \ 'path': l:command[0],
          \ 'args': l:command[1:],
          \ }])
  endif
endfunction

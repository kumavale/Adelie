" Vim filetype plugin
" Language: Adelie
" URL:      https://github.com/kumavale/Adelie

if exists('b:did_ftplugin')
  finish
endif
let b:did_ftplugin = 1
let s:cpo_save = &cpo
set cpo&vim

setlocal comments=s1:/*,mb:*,ex:*/,:///,://!,://
setlocal commentstring=//\ %s
setlocal formatoptions-=t formatoptions+=croql
setlocal suffixesadd=.ad
" The same as `adelie fmt`
setlocal expandtab shiftwidth=4 softtabstop=4

command! -buffer -bar AdelieFmt call adelie#fmt()

let b:undo_ftplugin = 'setlocal comments< commentstring< formatoptions< suffixesadd<'
      \ . ' expandtab< shiftwidth< softtabstop< | delcommand -buffer AdelieFmt'

let &cpo = s:cpo_save
unlet s:cpo_save

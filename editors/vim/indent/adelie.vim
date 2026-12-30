" Vim indent file
" Language: Adelie
" URL:      https://github.com/kumavale/Adelie

if exists('b:did_indent')
  finish
endif
let b:did_indent = 1

setlocal autoindent
setlocal indentexpr=GetAdelieIndent(v:lnum)
setlocal indentkeys=0{,0},0),0],0.,0?,0=else,0=where,0=&&,!^F,o,O

let b:undo_indent = 'setlocal autoindent< indentexpr< indentkeys<'

if exists('*GetAdelieIndent')
  finish
endif

" The same indentation as `adelie fmt`, except for a few cases, such as arguments that are on the line of another one
function! GetAdelieIndent(lnum) abort
  if s:continues_text(a:lnum)
    return -1
  endif
  let l:cursor = getpos('.')
  try
    return s:indent(a:lnum)
  finally
    call setpos('.', l:cursor)
  endtry
endfunction

function! s:indent(lnum) abort
  let l:text = getline(a:lnum)
  let [l:open_lnum, l:open_col] = s:find_open(a:lnum)
  let l:outer = l:open_lnum == 0 ? -shiftwidth() : indent(s:begin_of_block(l:open_lnum, l:open_col))
  if l:text =~# '^\s*[)\]}]'
    return l:outer
  endif
  let l:base = l:outer + shiftwidth()
  " A comment has the same indentation as the next line
  if l:text =~# '^\s*/[/*]'
    let l:next = s:next_code(a:lnum)
    let l:text = getline(l:next)
    if l:next == 0 || l:text =~# '^\s*[)\]}]'
      return l:base
    endif
  endif

  let l:prev = s:prev_code(a:lnum)
  if l:prev <= l:open_lnum && (l:prev == 0 || s:ends_with_open(l:open_lnum, l:open_col))
    return l:base
  endif
  let l:prev_text = s:code(l:prev)
  let l:is_block = l:open_lnum == 0 || getline(l:open_lnum)[l:open_col - 1] ==# '{'
  if l:prev_text =~# ',$' && l:is_block && s:is_in_where(l:prev, l:open_lnum)
    return l:text =~# '^\s*{' ? l:base : l:base + shiftwidth()
  endif
  if l:prev_text =~# '[,;]$' || l:prev_text =~# '^\s*#\[.*\]$'
    return l:base
  endif
  if l:text =~# '^\s*\%({\|\%(else\|where\)\>\)'
    return l:base
  endif
  " The patterns of `match`
  if l:text =~# '^\s*|[^|]' && l:is_block && l:prev_text !~# '=>'
    return l:base
  endif
  " The methods of a value in several lines are aligned with its last line
  if l:text =~# '^\s*\%(\.\.\@!\|?\)'
    return l:prev_text =~# '^\s*[)\]}]' && indent(l:prev) == l:base ? l:base : l:base + shiftwidth()
  endif
  if l:prev_text =~# '}$' && l:text !~# '^\s*\%(&&\|||\|[=+/%^|<>]\|[!*-]=\|as\>\)'
    return l:base
  endif
  " It is not known yet whether an empty line continues the previous one
  if l:text =~# '^\s*$' && l:prev_text !~# '\%([=+*/%^&|<-]\|=>\)$'
    return l:base
  endif
  return l:base + shiftwidth()
endfunction

" Whether `lnum` begins in a string or a comment that began in another line
function! s:continues_text(lnum) abort
  return a:lnum > 1 && s:is_in('String$\|BlockComment$', a:lnum - 1, strlen(getline(a:lnum - 1)) + 1)
endfunction

" Whether the position is in a syntax item that matches `pattern`
function! s:is_in(pattern, lnum, col) abort
  for l:id in synstack(a:lnum, a:col)
    if synIDattr(l:id, 'name') =~# a:pattern
      return 1
    endif
  endfor
  return 0
endfunction

function! s:is_text(lnum, col) abort
  return s:is_in('String$\|Comment$\|Character$', a:lnum, a:col)
endfunction

" The position of the bracket that contains the beginning of `lnum`
function! s:find_open(lnum) abort
  call cursor(a:lnum, 1)
  return searchpairpos('[(\[{]', '', '[)\]}]', 'bnW', 's:is_text(line("."), col("."))')
endfunction

" The line where `if`, whose `{` is at the end of another line, begins
function! s:begin_of_block(lnum, col) abort
  let l:lnum = a:lnum
  if getline(a:lnum)[a:col - 1] ==# '{'
    while l:lnum > 1 && getline(l:lnum) =~# '^\s*\%(&&\|||\)'
      let l:lnum = s:prev_code(l:lnum)
    endwhile
  endif
  return max([l:lnum, 1])
endfunction

" Whether nothing follows the bracket in its line
function! s:ends_with_open(lnum, col) abort
  return strlen(s:code(a:lnum)) <= a:col
endfunction

" The text of `lnum`, without the comment at the end
function! s:code(lnum) abort
  let l:text = substitute(getline(a:lnum), '\s\+$', '', '')
  if !s:is_in('Comment$', a:lnum, strlen(l:text))
    return l:text
  endif
  let l:end = 0
  let l:begin = match(l:text, '/[/*]')
  while l:begin >= 0
    if s:is_in('Comment$', a:lnum, l:begin + 1) && !(l:begin > 0 && s:is_in('Comment$', a:lnum, l:begin))
      let l:end = l:begin
    endif
    let l:begin = match(l:text, '/[/*]', l:begin + 1)
  endwhile
  return substitute(strpart(l:text, 0, l:end), '\s\+$', '', '')
endfunction

function! s:is_code(lnum) abort
  return getline(a:lnum) !~# '^\s*$' && !s:is_in('Comment$', a:lnum, indent(a:lnum) + 1)
endfunction

function! s:prev_code(lnum) abort
  let l:lnum = a:lnum - 1
  while l:lnum > 0 && !s:is_code(l:lnum)
    let l:lnum -= 1
  endwhile
  return l:lnum
endfunction

" 0 if there is no code after `lnum`
function! s:next_code(lnum) abort
  let l:lnum = a:lnum + 1
  while l:lnum <= line('$') && !s:is_code(l:lnum)
    let l:lnum += 1
  endwhile
  return l:lnum > line('$') ? 0 : l:lnum
endfunction

" Whether `lnum`, which ends with `,`, is in the conditions after `where`
function! s:is_in_where(lnum, open_lnum) abort
  let l:lnum = a:lnum
  while l:lnum > a:open_lnum
    let l:text = s:code(l:lnum)
    if l:text =~# '^\s*where\>'
      return 1
    elseif l:text !~# ',$'
      return 0
    endif
    let l:lnum = s:prev_code(l:lnum)
  endwhile
  return 0
endfunction

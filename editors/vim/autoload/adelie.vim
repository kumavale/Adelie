" Functions of the filetype plugin for Adelie
" URL: https://github.com/kumavale/Adelie

" Format the buffer with `adelie fmt`. If it fails, show the errors, and do not change the buffer
function! adelie#fmt() abort
  let l:command = adelie#find_command()
  if empty(l:command)
    return s:show_error('`' . s:command_name() . '` is not found. Install Adelie, or set `g:adelie_command` to its path')
  endif
  let l:old = getline(1, '$')
  " A line break in a string returned by `getline` is a NUL in the file
  if match(l:old, "\n") >= 0
    return s:show_error('cannot format a file that contains NUL')
  endif
  let [l:status, l:output, l:errors] = s:run([l:command, 'fmt', '-q', '--color', 'never', '-'], join(l:old, "\n") . "\n")
  if l:status != 0
    return s:show_error(empty(l:errors) ? 'failed to run `' . l:command . '`' : l:errors)
  endif
  call s:replace(l:old, split(l:output, "\n", 1)[:-2])
endfunction

function! s:command_name() abort
  return get(g:, 'adelie_command', 'adelie')
endfunction

" The full path of the compiler. Windows also looks for programs in the current directory, but the ones there may have
" been written by somebody else, so do not run them unless the path is specified
function! adelie#find_command() abort
  let l:name = s:command_name()
  if l:name =~# '[/\\]'
    return exepath(expand(l:name))
  endif
  let l:saved = exists('$NoDefaultCurrentDirectoryInExePath') ? $NoDefaultCurrentDirectoryInExePath : v:null
  let $NoDefaultCurrentDirectoryInExePath = '1'
  try
    let l:path = exepath(l:name)
  finally
    if l:saved is v:null
      unlet $NoDefaultCurrentDirectoryInExePath
    else
      let $NoDefaultCurrentDirectoryInExePath = l:saved
    endif
  endtry
  let l:directory = resolve(fnamemodify(l:path, ':p:h'))
  return l:directory ==? resolve(getcwd()) ? '' : l:path
endfunction

" Run `command` without a shell, and return the exit code, the standard output and the standard error
function! s:run(command, input) abort
  let l:result = {'status': -1, 'output': [], 'errors': []}
  if has('nvim')
    let l:job = jobstart(a:command, {
          \ 'stdout_buffered': 1,
          \ 'stderr_buffered': 1,
          \ 'on_stdout': {_, data, __ -> extend(l:result.output, data)},
          \ 'on_stderr': {_, data, __ -> extend(l:result.errors, data)},
          \ })
    call chansend(l:job, a:input)
    call chanclose(l:job, 'stdin')
    let l:result.status = jobwait([l:job])[0]
    return [l:result.status, join(l:result.output, "\n"), join(l:result.errors, "\n")]
  endif
  let l:job = job_start(a:command, {
        \ 'mode': 'raw',
        \ 'out_cb': {_, data -> add(l:result.output, data)},
        \ 'err_cb': {_, data -> add(l:result.errors, data)},
        \ })
  if job_status(l:job) !=# 'fail'
    call ch_sendraw(l:job, iconv(a:input, &encoding, 'utf-8'))
    call ch_close_in(l:job)
    while ch_status(l:job) !=# 'closed' || job_status(l:job) ==# 'run'
      sleep 2m
    endwhile
    let l:result.status = job_info(l:job).exitval
  endif
  let l:texts = map([l:result.output, l:result.errors], {_, texts -> iconv(join(texts, ''), 'utf-8', &encoding)})
  return [l:result.status] + l:texts
endfunction

" Replace only the lines that are different, so that the marks and the folds of the others are kept. Only the spaces and
" the line breaks are different, so the lines that contain the same characters except spaces correspond to each other
function! s:replace(old, new) abort
  let l:view = winsaveview()
  let l:count = s:count_characters(a:old, l:view.lnum, l:view.col)
  let l:lnum = 1
  let l:i = 0
  let l:j = 0
  while l:i < len(a:old)
    if l:j < len(a:new) && a:old[l:i] ==# a:new[l:j]
      let l:i += 1
      let l:j += 1
      let l:lnum += 1
      continue
    endif
    let l:removed = 1
    let l:lines = []
    let l:rest = s:count(a:old[l:i])
    while l:rest != 0 && l:j + len(l:lines) < len(a:new)
      if l:rest > 0
        let l:line = a:new[l:j + len(l:lines)]
        call add(l:lines, l:line)
        let l:rest -= s:count(l:line)
      else
        let l:rest += s:count(a:old[l:i + l:removed])
        let l:removed += 1
      endif
    endwhile
    let l:common = min([l:removed, len(l:lines)])
    if l:common > 0
      call setline(l:lnum, l:lines[: l:common - 1])
    endif
    if l:removed > l:common
      call deletebufline('%', l:lnum + l:common, l:lnum + l:removed - 1)
    elseif len(l:lines) > l:common
      call append(l:lnum + l:common - 1, l:lines[l:common :])
    endif
    let l:i += l:removed
    let l:j += len(l:lines)
    let l:lnum += len(l:lines)
  endwhile
  let [l:lnum, l:col] = s:find_character(a:new, l:count)
  let l:view.topline = max([l:view.topline + l:lnum - l:view.lnum, 1])
  let l:view.lnum = l:lnum
  let l:view.col = l:col
  let l:view.curswant = l:col
  call winrestview(l:view)
endfunction

" The number of characters before the cursor except spaces, which are not changed by `adelie fmt`
function! s:count_characters(lines, lnum, col) abort
  let l:before = a:lines[: a:lnum - 1]
  let l:before[-1] = strpart(l:before[-1], 0, a:col)
  return s:count(join(l:before, ''))
endfunction

function! s:count(text) abort
  return strchars(substitute(a:text, '\s\+', '', 'g'), 1)
endfunction

" The position after `count` characters except spaces
function! s:find_character(lines, count) abort
  let l:rest = a:count
  let l:lnum = 1
  for l:line in a:lines
    let l:len = s:count(l:line)
    if l:rest < l:len
      return [l:lnum, matchend(l:line, '^\%(\s*\S\)\{' . l:rest . '}\s*')]
    endif
    let l:rest -= l:len
    let l:lnum += 1
  endfor
  return [len(a:lines), 0]
endfunction

function! s:show_error(message) abort
  echohl ErrorMsg
  for l:line in split(a:message, '\r\=\n')
    echomsg l:line
  endfor
  echohl None
endfunction

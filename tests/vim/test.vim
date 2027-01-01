" `tests/vim.rs`から、Vimで実行する。違った内容を、`$ADELIE_RESULT`に書く
set nocompatible encoding=utf-8 noswapfile viminfo= shortmess+=A
scriptencoding utf-8
let &runtimepath = $ADELIE_ROOT . '/editors/vim,' . &runtimepath
filetype plugin indent on
syntax on

let s:result = []

function! s:expect(name, expected, actual) abort
  if a:expected !=# a:actual
    call add(s:result, a:name . ': expected ' . string(a:expected) . ', found ' . string(a:actual))
  endif
endfunction

function! s:open(name, lines) abort
  execute 'edit!' a:name
  silent %delete _
  call setline(1, a:lines)
endfunction

function! s:text() abort
  return getline(1, '$')
endfunction

" 拡張子で、種類が分かる
function! s:test_filetype() abort
  edit! a.ad
  call s:expect('filetype', 'adelie', &filetype)
  call s:expect('syntax', 'adelie', b:current_syntax)
  call s:expect('commentstring', '// %s', &commentstring)
  call s:expect('shiftwidth', [4, 1], [shiftwidth(), &expandtab])
  setfiletype text
  set filetype=text
  call s:expect('undo', ['', 0], [&indentexpr, exists(':AdelieFmt')])
endfunction

" `[行, 調べる文字, 種類]`。種類は、`hi def link`の前の名前
function! s:test_highlight() abort
  let l:cases = [
        \ ['pub fn main() {}', 'pub', 'Keyword'],
        \ ['pub fn main() {}', 'fn', 'Keyword'],
        \ ['pub fn main() {}', 'main', 'Function'],
        \ ['fn .ctor() {}', '.ctor', 'Keyword'],
        \ ['let a: fn(i32) = b;', 'fn', 'Keyword'],
        \ ['let a: fn(i32) = b;', 'i32', 'BasicType'],
        \ ['let a: fn(i32) = b;', 'a', ''],
        \ ['let a: Vec<T> = Vec::from(b);', 'Vec', 'Type'],
        \ ['let a: Vec<T> = Vec::from(b);', 'from', 'Call'],
        \ ['Console::WriteLine(a.ToString())', 'ToString', 'Call'],
        \ ['a.collect::<i32>()', 'collect', 'Call'],
        \ ['if a { } else { }', 'if', 'Conditional'],
        \ ['while (a) {}', 'while', 'Repeat'],
        \ ["'a: loop { break 'a; }", "'a", 'Label'],
        \ ["let a = 'a';", "'a'", 'Character'],
        \ ["let a = b'\\n';", "b'", 'Character'],
        \ ["let a = b'\\n';", '\\n', 'Escape'],
        \ ["let a = '\\'';", ';', ''],
        \ ['self.a', 'self', 'Self'],
        \ ['1 + 0x1f + 0b1_0u8', '1', 'Number'],
        \ ['1 + 0x1f + 0b1_0u8', '0x1f', 'Number'],
        \ ['1 + 0x1f + 0b1_0u8', '0u8', 'Number'],
        \ ['1.5e-3', '5e', 'Float'],
        \ ['1.max(2)', '1', 'Number'],
        \ ['1.max(2)', 'max', 'Call'],
        \ ['1..<3', '1', 'Number'],
        \ ['println!("a")', 'println!', 'Macro'],
        \ ['assert_eq!(a, b)', 'assert_eq!', 'Macro'],
        \ ['print != a', 'print', ''],
        \ ['"a {b} \n"', 'a', 'String'],
        \ ['"a {b} \n"', 'b', 'String'],
        \ ['"a {b} \n"', '\\n', 'Escape'],
        \ ['"\"b" c', 'b', 'String'],
        \ ['"\"b" c', 'c', ''],
        \ ['println!("a {b}")', 'a', 'FormatString'],
        \ ['println!("a {b}")', '{', 'Special'],
        \ ['println!("a {b}")', 'b', 'Placeholder'],
        \ ['println!("{a.len() + 1:>8.2}")', 'len', 'Call'],
        \ ['println!("{a.len() + 1:>8.2}")', '1', 'Number'],
        \ ['println!("{a.len() + 1:>8.2}")', ':>8.2', 'Spec'],
        \ ['println!("{Color::Red}")', '::Red', 'Placeholder'],
        \ ['println!("{Color::Red}")', 'Red', 'Type'],
        \ ['println!("{{a}} {}")', '{{', 'Brace'],
        \ ['println!("{{a}} {}")', 'a', 'FormatString'],
        \ ['println!("{") + a', 'a', ''],
        \ ['println!("{a", b) + c', 'c', ''],
        \ ['println!(r#"{a} "" \n"#, b)', '{', 'Special'],
        \ ['println!(r#"{a} "" \n"#, b)', '\\n', 'RawFormatString'],
        \ ['println!(r#"{a} "" \n"#, b)', 'b', ''],
        \ ['r"\" + a', 'a', ''],
        \ ['r#"a"b"# + c', 'b', 'RawString'],
        \ ['r#"a"b"# + c', 'c', ''],
        \ ['#[derive(Clone)]', 'Clone', 'Attribute'],
        \ ['#[link(name = "a]")] struct A;', 'name', 'Attribute'],
        \ ['#[link(name = "a]")] struct A;', ']")', 'String'],
        \ ['#[link(name = "a]")] struct A;', 'struct', 'Structure'],
        \ ['a // "b', 'b', 'Comment'],
        \ ['/// a', 'a', 'DocComment'],
        \ ['//// a', 'a', 'Comment'],
        \ ['// TODO: a', 'TODO', 'Todo'],
        \ ['/* /* a */ b */ c', 'b', 'BlockComment'],
        \ ['/* /* a */ b */ c', 'c', ''],
        \ ['"http://a" + b', 'b', ''],
        \ ]
  call s:open('a.ad', map(copy(l:cases), {_, case -> case[0]}))
  for l:i in range(len(l:cases))
    let [l:line, l:part, l:group] = l:cases[l:i]
    let l:col = match(l:line, '\C\V' . (l:part =~# '^\h\w*$' ? '\<' . l:part . '\>' : l:part)) + 1
    let l:name = synIDattr(synID(l:i + 1, l:col, 1), 'name')
    call s:expect(l:line . ' | ' . l:part, l:group ==# '' ? '' : 'adelie' . l:group, l:name)
  endfor

  " 複数行の文字列とコメント
  call s:open('a.ad', ['let a = "', 'fn " + b /*', 'fn', '*/ fn'])
  let l:names = map([[2, 1], [2, 8], [3, 1], [4, 4]], {_, at -> synIDattr(synID(at[0], at[1], 1), 'name')})
  call s:expect('lines', ['adelieString', '', 'adelieBlockComment', 'adelieKeyword'], l:names)
endfunction

" 字下げを全て取り除いても、`adelie fmt`と同じ字下げに戻る
function! s:test_indent() abort
  for l:path in split($ADELIE_FILES, "\n")
    let l:lines = readfile(l:path)
    call s:open('a.ad', l:lines)
    " 複数行の文字列やコメントの中は、変えない
    let l:begins = range(1, len(l:lines))
    call filter(l:begins, {_, lnum -> lnum == 1 || join(map(synstack(lnum - 1, col([lnum - 1, '$'])), {_, id -> synIDattr(id, 'name')})) !~# 'String\|Block'})
    for l:lnum in l:begins
      call setline(l:lnum, substitute(l:lines[l:lnum - 1], '^\s\+', '', ''))
    endfor
    silent normal! gg=G
    let l:actual = s:text()
    for l:i in range(len(l:lines))
      call s:expect(l:path . ':' . (l:i + 1), l:lines[l:i], l:actual[l:i])
    endfor
  endfor
endfunction

" 入力しながらの字下げ
function! s:test_typing() abort
  let l:lines = [
        \ 'fn main() {',
        \ 'let a = b',
        \ '.c(|d| {',
        \ 'd',
        \ '})',
        \ '.e();',
        \ 'if a',
        \ '&& b',
        \ '{',
        \ 'f(',
        \ 'a,',
        \ ');',
        \ '} else {',
        \ '"',
        \ 'a";',
        \ '}',
        \ '// g',
        \ 'g',
        \ '}',
        \ ]
  call s:open('a.ad', [])
  set formatoptions-=o formatoptions-=r
  execute 'normal! i' . join(l:lines, "\<CR>")
  call s:expect('typing', [
        \ 'fn main() {',
        \ '    let a = b',
        \ '        .c(|d| {',
        \ '            d',
        \ '        })',
        \ '        .e();',
        \ '    if a',
        \ '        && b',
        \ '    {',
        \ '        f(',
        \ '            a,',
        \ '        );',
        \ '    } else {',
        \ '        "',
        \ '        a";',
        \ '    }',
        \ '    // g',
        \ '    g',
        \ '}',
        \ ], s:text())
endfunction

function! s:test_fmt() abort
  " カーソルとマークは、同じ文字のところに残る
  call s:open('a.ad', ['', '', 'fn  あ( ){', 'a( 1,"い" );b;', '', '', '', 'c;', '}'])
  call cursor(4, 12)
  call s:expect('before', ')', getline('.')[col('.') - 1])
  call setpos("'a", [0, 8, 1, 0])
  " ここまでの変更と、別に元に戻せるようにする
  let &undolevels = &undolevels
  AdelieFmt
  let l:expected = ['fn あ() {', '    a(1, "い"); b;', '', '    c;', '}']
  call s:expect('fmt', l:expected, s:text())
  call s:expect('cursor', [2, ')'], [line('.'), getline('.')[col('.') - 1]])
  call s:expect('mark', 4, line("'a"))
  " 1回で元に戻せる
  silent undo
  call s:expect('undo', 9, line('$'))
  silent redo

  " 整形してある場合は、何も変えない
  let l:tick = b:changedtick
  AdelieFmt
  call s:expect('unchanged', l:tick, b:changedtick)

  let l:cases = [
        \ [['fn f() {', '}'], ['fn f() {}']],
        \ [['fn f() {}', '', ''], ['fn f() {}']],
        \ [['', 'fn f() {}'], ['fn f() {}']],
        \ [['fn f() {a;', '}'], ['fn f() { a;', '}']],
        \ [['fn f()', '', '{', 'a;}', '', '', 'b'], ['fn f() {', '    a; }', '', 'b']],
        \ [[''], ['']],
        \ [['', '', ''], ['']],
        \ ]
  for [l:old, l:new] in l:cases
    call s:open('a.ad', l:old)
    call cursor(line('$'), 1)
    AdelieFmt
    call s:expect(string(l:old), l:new, s:text())
  endfor

  " 保存する時に整形する。エラーの場合は、何も変えずに保存する
  autocmd BufWritePre *.ad AdelieFmt
  call s:open('b.ad', ['fn  f() {}'])
  silent write!
  call s:expect('write', ['fn f() {}'], readfile('b.ad'))
  call s:open('b.ad', ['fn  f() {'])
  redir => l:message
  silent write!
  redir END
  call s:expect('write error', ['fn  f() {'], readfile('b.ad'))
  autocmd! BufWritePre *.ad
  call s:expect('error', ['fn  f() {'], s:text())
  call s:expect('message', 1, l:message =~# 'unclosed delimiter')

  " 今のディレクトリにあるプログラムは、実行しない
  let l:command = g:adelie_command
  let g:adelie_command = fnamemodify(l:command, ':t')
  let l:path = $PATH
  let l:directory = getcwd()
  let l:program_directory = fnamemodify(l:command, ':h')
  if has('win32unix')
    let l:program_directory = substitute(l:program_directory, '^\(\a\):', '/\l\1', '')
  endif
  let $PATH = l:program_directory . (has('win32') ? ';' : ':') . $PATH
  call s:open('a.ad', ['fn  f() {}'])
  execute 'cd' fnameescape(l:program_directory)
  redir => l:message
  silent AdelieFmt
  redir END
  call s:expect('current directory', ['fn  f() {}'], s:text())
  call s:expect('not found', 1, l:message =~# 'is not found')
  execute 'cd' fnameescape(l:directory)
  AdelieFmt
  call s:expect('PATH', ['fn f() {}'], s:text())
  let $PATH = l:path
  let g:adelie_command = l:command
endfunction

" 言語サーバーを、拡張機能に登録する。拡張機能の代わりに、同じ名前の関数を使う
function! s:test_language_server() abort
  call mkdir('fake/autoload', 'p')
  call writefile([
        \ 'function! lsp#register_server(server) abort',
        \ '  call add(g:servers, [a:server.name, a:server.allowlist, a:server.cmd(a:server)])',
        \ 'endfunction',
        \ ], 'fake/autoload/lsp.vim')
  let &runtimepath .= ',' . getcwd() . '/fake'
  function! LspAddServer(servers) abort
    call add(g:servers, a:servers)
  endfunction
  runtime plugin/adelie.vim
  let l:command = exepath(g:adelie_command)
  let l:expected = [
        \ ['adelie', ['adelie'], [l:command, 'lsp']],
        \ [{'name': 'adelie', 'filetype': ['adelie'], 'path': l:command, 'args': ['lsp']}],
        \ ]
  let g:servers = []
  doautocmd User lsp_setup
  doautocmd User LspSetup
  call s:expect('servers', l:expected, g:servers)

  let g:servers = []
  let g:adelie_language_server = 0
  doautocmd User lsp_setup
  doautocmd User LspSetup
  call s:expect('disabled', [], g:servers)
  unlet g:adelie_language_server

  let l:saved = g:adelie_command
  let g:adelie_command = './unknown'
  doautocmd User lsp_setup
  doautocmd User LspSetup
  call s:expect('no compiler', [['adelie', ['adelie'], []]], g:servers)
  let g:adelie_command = l:saved
endfunction

try
  call s:test_filetype()
  call s:test_highlight()
  call s:test_indent()
  call s:test_typing()
  call s:test_fmt()
  call s:test_language_server()
  call add(s:result, 'done')
catch
  call add(s:result, v:exception . ' at ' . v:throwpoint)
endtry
call writefile(s:result, $ADELIE_RESULT)
qall!

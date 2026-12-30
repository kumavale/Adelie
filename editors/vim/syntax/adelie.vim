" Vim syntax file
" Language: Adelie
" URL:      https://github.com/kumavale/Adelie

if exists('b:current_syntax')
  finish
endif
let s:cpo_save = &cpo
set cpo&vim

syn case match
syn iskeyword a-z,A-Z,48-57,_

" Names
syn match   adelieType        /\<\u\w*\>/
syn match   adelieCall        /\<[a-z_]\w*\ze\%(::<\|(\)/
syn match   adelieCall        /\.\@1<=\u\w*\ze\%(::<\|(\)/
syn match   adelieFunction    /\<\h\w*\>/ contained

" Keywords. A test of `src/syntax/lexer.rs` compares them with the ones of the compiler
syn keyword adelieKeyword     as dyn extern impl let mod pub use where
syn keyword adelieKeyword     fn nextgroup=adelieFunction skipwhite
syn match   adelieKeyword     /\.ctor\>/
syn keyword adelieStructure   class enum struct trait
syn keyword adelieConditional else if match
syn keyword adelieRepeat      for in loop while
syn keyword adelieStatement   break continue return
syn keyword adelieStorage     mut
syn keyword adelieSelf        crate self super
syn keyword adelieBoolean     false true
syn keyword adelieType        Self
syn keyword adelieBasicType   bool char f32 f64 string
syn keyword adelieBasicType   i8 i16 i32 i64 u8 u16 u32 u64

" Built-in functions. The first argument of the ones in the second line is a format string
syn match   adelieMacro       /\<\%(assert\|assert_eq\|assert_ne\|dbg\|include_bytes\|include_dir\|include_str\|matches\|read_line\)!=\@!/
syn match   adelieMacro       /\<\%(eprint\|eprintln\|format\|panic\|print\|println\)!=\@!/ nextgroup=adelieFormatOpen
syn match   adelieFormatOpen  /(\_s*\ze\%(r#*\)\="/ contained nextgroup=adelieFormatString,adelieRawFormatString

" Numbers. `1.max(2)` and `1..<3` do not contain floating-point numbers
syn match   adelieNumber      /\<\d[0-9_]*\%([iu]\%(8\|16\|32\|64\)\|f32\|f64\)\=\>/
syn match   adelieNumber      /\<0\%(x[0-9A-Fa-f_]\+\|o[0-7_]\+\|b[01_]\+\)\%([iu]\%(8\|16\|32\|64\)\)\=\>/
syn match   adelieFloat       /\<\d[0-9_]*\.[A-Za-z_.]\@!\d*[0-9_]*\%([eE][+-]\=\d[0-9_]*\)\=\%(f32\|f64\)\=/
syn match   adelieFloat       /\<\d[0-9_]*[eE][+-]\=\d[0-9_]*\%(f32\|f64\)\=\>/

" Characters and the names of loops
syn match   adelieEscape      /\\\%([nrt0\\'"]\|x[0-7]\x\|u{\x\{1,6}}\|$\)/ contained
syn match   adelieLabel       /'\h\w*\>'\@!/
syn match   adelieCharacter   /\%(\<b\)\='\%([^\\']\|\\\%([nrt0\\'"]\|x[0-7]\x\|u{\x\{1,6}}\)\)'/ contains=adelieEscape

" Strings
syn region  adelieString      matchgroup=adelieQuote start=/"/ skip=/\\\\\|\\"/ end=/"/ contains=adelieEscape,@Spell
syn region  adelieRawString   matchgroup=adelieQuote start=/\<r\z(#*\)"/ end=/"\z1/ contains=@Spell
syn region  adelieFormatString    matchgroup=adelieQuote start=/"/ skip=/\\\\\|\\"/ end=/"/ contained contains=adelieEscape,adelieBrace,adeliePlaceholder,@Spell
syn region  adelieRawFormatString matchgroup=adelieQuote start=/r\z(#*\)"/ end=/"\z1/ contained contains=adelieBrace,adeliePlaceholder,@Spell
" `{name}`, `{a + b:>8.2}`
syn region  adeliePlaceholder matchgroup=adelieSpecial start=/{\ze[^"{}]*}/ end=/}/ contained oneline contains=@adelieExpression,adelieSpec
syn match   adelieSpec        /:\@1<!:\%(.\=[<>^]\)\=[-+#0-9A-Za-z_.$?]*\ze\s*}/ contained
syn match   adelieBrace       /{{\|}}/ contained
syn cluster adelieExpression  contains=adelieBasicType,adelieBoolean,adelieCall,adelieCharacter,adelieFloat,adelieKeyword,adelieNumber,adelieSelf,adelieType

" Attributes, such as `#[derive(Clone)]`
syn region  adelieAttribute   start=/#\[/ end=/\]/ contains=adelieString

" Comments
syn keyword adelieTodo        FIXME NOTE TODO XXX contained
syn region  adelieComment     start=/\/\// end=/$/ contains=adelieTodo,@Spell
syn region  adelieDocComment  start=/\/\/!/ start=/\/\/\/\/\@!/ end=/$/ contains=adelieTodo,@Spell
syn region  adelieBlockComment start=/\/\*/ end=/\*\// contains=adelieBlockComment,adelieTodo,@Spell

syn sync minlines=200 maxlines=500

hi def link adelieAttribute       PreProc
hi def link adelieBasicType       Type
hi def link adelieBlockComment    Comment
hi def link adelieBoolean         Boolean
hi def link adelieBrace           Special
hi def link adelieCall            Function
hi def link adelieCharacter       Character
hi def link adelieComment         Comment
hi def link adelieConditional     Conditional
hi def link adelieDocComment      SpecialComment
hi def link adelieEscape          Special
hi def link adelieFloat           Float
hi def link adelieFormatString    String
hi def link adelieFunction        Function
hi def link adelieKeyword         Keyword
hi def link adelieLabel           Label
hi def link adelieMacro           Macro
hi def link adelieNumber          Number
hi def link adelieQuote           String
hi def link adelieRawFormatString String
hi def link adelieRawString       String
hi def link adelieRepeat          Repeat
hi def link adelieSelf            Constant
hi def link adelieSpec            Special
hi def link adelieSpecial         Special
hi def link adelieStatement       Statement
hi def link adelieStorage         StorageClass
hi def link adelieString          String
hi def link adelieStructure       Structure
hi def link adelieTodo            Todo
hi def link adelieType            Type

let b:current_syntax = 'adelie'

let &cpo = s:cpo_save
unlet s:cpo_save

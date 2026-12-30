" Vim treats `*.ad` as X resources (`xdefaults`) by default, so overwrite it
autocmd BufRead,BufNewFile *.ad set filetype=adelie

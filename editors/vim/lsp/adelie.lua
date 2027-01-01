-- The settings of the language server for Neovim 0.11 or later. To use it, write `vim.lsp.enable('adelie')`

return {
  cmd = function(dispatchers)
    local command = vim.fn['adelie#lsp#command']()
    if vim.tbl_isempty(command) then
      error('`adelie` is not found. Install Adelie, or set `vim.g.adelie_command` to its path', 0)
    end
    return vim.lsp.rpc.start(command, dispatchers)
  end,
  filetypes = { 'adelie' },
  root_markers = { 'adelie.toml', '.git' },
}

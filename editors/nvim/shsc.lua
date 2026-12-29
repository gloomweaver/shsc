-- Haskell through `shsc lsp`. Needs Neovim 0.11 or later and no plugins.
-- Copy to ~/.config/nvim/plugin/shsc.lua
vim.lsp.config("shsc", {
  cmd = { vim.fn.exepath("shsc") ~= "" and "shsc" or vim.fn.expand("~/.local/bin/shsc"), "lsp" },
  filetypes = { "haskell", "lhaskell" },
  root_dir = function(buf, done)
    -- What `import C` makes of a header is for the server that opened it.
    local running = vim.lsp.get_clients({ name = "shsc" })[1]
    if running and vim.api.nvim_buf_get_name(buf):find("/shsc/c/", 1, true) then return done(running.root_dir) end
    local cabal = vim.fs.root(buf, function(name) return name:match("%.cabal$") ~= nil end)
    done(cabal or vim.fs.root(buf, { "cabal.project", ".git" }) or vim.fs.dirname(vim.api.nvim_buf_get_name(buf)))
  end,
})
vim.lsp.enable("shsc")

vim.api.nvim_create_autocmd("LspAttach", {
  callback = function(ev)
    local client = vim.lsp.get_client_by_id(ev.data.client_id)
    if not client or client.name ~= "shsc" then return end
    vim.lsp.inlay_hint.enable(true, { bufnr = ev.buf })
    -- Completion while typing; <C-n> selects, <C-y> accepts and adds the import if
    -- needed. Neovim's default does not show a menu with only one entry.
    if not vim.api.nvim_get_option_info2("completeopt", {}).was_set then
      vim.o.completeopt = "menuone,noselect,popup"
    end
    vim.lsp.completion.enable(true, client.id, ev.buf, { autotrigger = true })
    local map = function(key, f, desc) vim.keymap.set("n", key, f, { buffer = ev.buf, desc = desc }) end
    -- Neovim itself has K (type), grn (rename), gra (quick fix), grr (uses), gO (outline).
    map("gd", vim.lsp.buf.definition, "Go to definition")
    map("gD", vim.lsp.buf.declaration, "Go to declaration, for C the header")
    -- Neovim opens a list even for the one place there is.
    map("gri", function()
      vim.lsp.buf.implementation({
        on_list = function(found)
          vim.fn.setqflist({}, " ", found)
          vim.cmd(#found.items == 1 and "cfirst" or "copen")
        end,
      })
    end, "Go to implementation, for C the code of the function")
    map("<leader>f", function() vim.lsp.buf.format({ name = "shsc" }) end, "Format as shsc fmt does")
    -- `vim.g.shsc_format_on_save = true` in init.lua formats whenever a file is saved.
    vim.api.nvim_create_autocmd("BufWritePre", {
      group = vim.api.nvim_create_augroup("shsc_format_" .. ev.buf, { clear = true }),
      buffer = ev.buf,
      callback = function()
        if vim.g.shsc_format_on_save then vim.lsp.buf.format({ name = "shsc", bufnr = ev.buf }) end
      end,
    })
    map("<leader>h", function()
      vim.lsp.inlay_hint.enable(not vim.lsp.inlay_hint.is_enabled({ bufnr = ev.buf }), { bufnr = ev.buf })
    end, "Type hints on or off")
  end,
})
vim.diagnostic.config({ virtual_text = true })

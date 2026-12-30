-- Haskell through `shsc lsp`. Needs Neovim 0.11 or later and no plugins.
-- Copy to ~/.config/nvim/plugin/shsc.lua
-- `vim.g.shsc_path` names another program than the one from the PATH.
local function program()
  if vim.g.shsc_path then return vim.fn.expand(vim.g.shsc_path) end
  -- The PATH of an editor that was not started from a shell lacks some of these.
  local dirs = { vim.fn.expand("~/.local/bin"), "/opt/homebrew/bin", "/usr/local/bin", "/home/linuxbrew/.linuxbrew/bin" }
  local found = vim.fn.exepath("shsc")
  for _, dir in ipairs(dirs) do
    if found == "" then found = vim.fn.exepath(dir .. "/shsc") end
  end
  return found ~= "" and found or "shsc"
end

-- Files that belong to no project of the user: packages, C libraries, what
-- `import C` makes of a header, and the standard library.
local function foreign(file)
  for _, part in ipairs({ "/.shsc/store/", "/.shsc/c/", "/shsc/c/" }) do
    if file:find(part, 1, true) then return true end
  end
  return vim.fs.root(file, "Shsc/Base.hs") ~= nil
end

local told = false
vim.lsp.config("shsc", {
  cmd = { program(), "lsp" },
  -- More folders to look for modules in, relative to the project.
  init_options = { sourceDirs = vim.g.shsc_source_dirs },
  filetypes = { "haskell", "lhaskell" },
  root_dir = function(buf, done)
    if vim.fn.executable(program()) == 0 then
      if not told then
        vim.notify('shsc is not installed. Install it with "brew install gloomweaver/tap/shsc" and start Neovim again.', vim.log.levels.WARN)
      end
      told = true
      return
    end
    local file = vim.api.nvim_buf_get_name(buf)
    if foreign(file) then
      -- For the server of the file that led here, which knows the project.
      local before = vim.fn.bufnr("#")
      local from = before > 0 and vim.lsp.get_clients({ name = "shsc", bufnr = before })[1] or vim.lsp.get_clients({ name = "shsc" })[1]
      if from then return done(from.root_dir) end
    end
    local cabal = function(name) return name:match("%.cabal$") ~= nil end
    done(vim.fs.root(buf, { "shsc.toml", "shsc.yaml" }) or vim.fs.root(buf, cabal) or vim.fs.root(buf, { "cabal.project", "stack.yaml", ".git" }) or vim.fs.dirname(file))
  end,
})
vim.lsp.enable("shsc")

-- Projects share these, so they are only there to be read.
vim.api.nvim_create_autocmd("BufReadPost", {
  pattern = { "*/.shsc/store/*", "*/.shsc/c/*", "*/shsc/c/*" },
  callback = function(ev)
    vim.bo[ev.buf].readonly = true
    vim.bo[ev.buf].modifiable = false
  end,
})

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
    -- Signatures to add, above definitions without one; `grx` adds the one at the cursor.
    if vim.lsp.codelens.enable then vim.lsp.codelens.enable(true, { bufnr = ev.buf }) end
    -- The other uses of the name under the cursor.
    local uses = vim.api.nvim_create_augroup("shsc_uses_" .. ev.buf, { clear = true })
    vim.api.nvim_create_autocmd("CursorHold", { group = uses, buffer = ev.buf, callback = function() vim.lsp.buf.document_highlight() end })
    vim.api.nvim_create_autocmd({ "CursorMoved", "InsertEnter" }, { group = uses, buffer = ev.buf, callback = function() vim.lsp.buf.clear_references() end })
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

-- Run as the init file: CHECK_LEGACY=/patched/source CHECK_PLUGIN=/local/plugin
-- CHECK_MODE=unified|legacy CHECK_ORDER=legacy-first|new-first nvim --headless -u this-file
local legacy = assert(vim.env.CHECK_LEGACY)
local plugin = assert(vim.env.CHECK_PLUGIN)
local unified = vim.env.CHECK_MODE == "unified"
vim.g.mapleader = " "
vim.env.HERDR_ENV, vim.env.REX_BLOCK = "1", nil
vim.opt.packpath = { vim.env.VIMRUNTIME }
local paths = { vim.env.VIMRUNTIME, legacy }
if unified then
  table.insert(paths, vim.env.CHECK_ORDER == "new-first" and 2 or 3, plugin)
end
vim.opt.runtimepath = paths

-- Execute the actual Rust-generated VimEnter command, including format! escapes.
local source = table.concat(vim.fn.readfile(legacy .. "/src/daemon/mod.rs"), "\n")
local command = assert(source:match('let vim_enter = format!%(%s*"(.-)",%s*root ='))
command = command:gsub("\\\n%s*", "")
command = command:gsub("{root:%?}", function() return string.format("%q", legacy) end)
command = command:gsub("{{", "{"):gsub("}}", "}")
vim.cmd(command)
if unified then require("herdr-rex-nvim").setup({}) end

vim.api.nvim_create_autocmd("VimEnter", { once = true, callback = function()
  local ok, err = xpcall(function()
    local namespace = unified and "herdr-rex-nvim" or "herdr-nvim"
    local comments = require(namespace .. ".comments")
    vim.ui.input = function(_, callback) callback("shared sidebar annotation") end
    vim.api.nvim_buf_set_lines(0, 0, -1, false, { "first", "second" })
    vim.cmd("Herdr comment")
    vim.api.nvim_win_set_cursor(0, { 2, 0 })
    local mapping = vim.fn.maparg(" ac", "n", false, true)
    assert(type(mapping.callback) == "function", "Annotation mapping missing")
    mapping.callback()
    assert(#comments.list() == 2, "Command and mapping used different annotation state")
    vim.cmd("Herdr list")
    assert(#vim.api.nvim_buf_get_lines(0, 0, -1, false) == 2, "Comment list lost an annotation")
    if unified then
      assert(package.loaded["herdr-nvim"] == nil, "Legacy annotation module was injected")
      assert(package.loaded["herdr-nvim.commands"] == nil, "Legacy command loader replaced :Herdr")
    end
    print("PASS sidebar startup: " .. vim.env.CHECK_MODE .. " / " .. (vim.env.CHECK_ORDER or "legacy-only"))
  end, debug.traceback)
  if not ok then print(err) end
  vim.cmd(ok and "qa!" or "cquit 1")
end })

-- Core Vim Options
local opt = vim.opt

-- File handling
opt.swapfile = false
opt.hidden = true
opt.fixendofline = false

-- Editing
opt.shiftwidth = 2
opt.expandtab = true
opt.cursorline = true

-- Search
opt.hlsearch = true
opt.ignorecase = true

-- Folding
opt.foldmethod = "syntax"
opt.foldlevelstart = 20
opt.foldenable = false

-- Visual
opt.background = "dark"
opt.termguicolors = true
opt.confirm = true

-- Use global clipboard
opt.clipboard:append("unnamedplus")

-- Return the module (optional but good practice)
return {}

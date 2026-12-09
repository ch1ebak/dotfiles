-- OPTIONS
local o = vim.o
local cmd = vim.cmd
local opt = vim.opt
local api = vim.api

-- Color Scheme
vim.o.background = "dark"
vim.cmd("colorscheme tokyonight")

-- Transparency
vim.api.nvim_set_hl(0, "Normal", { bg = "none" })
vim.api.nvim_set_hl(0, "NormalNC", { bg = "none" })
vim.api.nvim_set_hl(0, "EndOfBuffer", { bg = "none" })

-- Tabline
opt.showtabline = 2 -- Always show tabline (0=never, 1=when multiple tabs, 2=always)
opt.tabline = ''    -- Use default tabline (empty string uses built-in)

-- Transparent tabline appearance
cmd([[
  hi TabLineFill guibg=NONE ctermfg=242 ctermbg=NONE
  hi TabLineSel guifg=#1a1b26 guibg=#7aa2f7
  hi TabLine guibg=#1a1b26 guifg=#a9b1d6
]])

-- Statusline
-- Customized, based on https://nuxsh.is-a.dev/blog/custom-nvim-statusline.html
cmd "highlight StatusBG guibg=#1a1b26 guifg=#a9b1d6"
cmd "highlight StatusLineExtra guifg=#1a1b26 guibg=#7aa2f7"
cmd "highlight StatusLineAccent guifg=#1a1b26 guibg=#9ece6a"
cmd "highlight StatuslineAccent guifg=#1a1b26 guibg=#7aa2f7"
cmd "highlight StatuslineInsertAccent guifg=#1a1b26 guibg=#e0af68"
cmd "highlight StatuslineVisualAccent guifg=#1a1b26 guibg=#f7768e"
cmd "highlight StatuslineReplaceAccent guifg=#1a1b26 guibg=#7dcfff"
cmd "highlight StatuslineCmdLineAccent guifg=#1a1b26 guibg=#bb9af7"
cmd "highlight StatuslineTerminalAccent guifg=#1a1b26 guibg=#a9b1d6"

local modes = {
  ["n"] = "NORMAL",
  ["no"] = "NORMAL",
  ["v"] = "VISUAL",
  ["V"] = "VISUAL LINE",
  [""] = "VISUAL BLOCK",
  ["s"] = "SELECT",
  ["S"] = "SELECT LINE",
  [""] = "SELECT BLOCK",
  ["i"] = "INSERT",
  ["ic"] = "INSERT",
  ["R"] = "REPLACE",
  ["Rv"] = "VISUAL REPLACE",
  ["c"] = "COMMAND",
  ["cv"] = "VIM EX",
  ["ce"] = "EX",
  ["r"] = "PROMPT",
  ["rm"] = "MOAR",
  ["r?"] = "CONFIRM",
  ["!"] = "SHELL",
  ["t"] = "TERMINAL",
}

local function mode()
  local current_mode = vim.api.nvim_get_mode().mode
  return string.format(" %s ", modes[current_mode]):upper()
end

local function update_mode_colors()
  local current_mode = vim.api.nvim_get_mode().mode
  local mode_color = "%#StatusLineAccent#"
  if current_mode == "n" then
    mode_color = "%#StatuslineAccent#"
  elseif current_mode == "i" or current_mode == "ic" then
    mode_color = "%#StatuslineInsertAccent#"
  elseif current_mode == "v" or current_mode == "V" or current_mode == "" then
    mode_color = "%#StatuslineVisualAccent#"
  elseif current_mode == "R" then
    mode_color = "%#StatuslineReplaceAccent#"
  elseif current_mode == "c" then
    mode_color = "%#StatuslineCmdLineAccent#"
  elseif current_mode == "t" then
    mode_color = "%#StatuslineTerminalAccent#"
  end
  return mode_color
end

local function filepath()
  local fpath = vim.fn.fnamemodify(vim.fn.expand "%", ":~:.:h")
  if fpath == "" or fpath == "." then
    return " "
  end

  return string.format(" %%<%s/", fpath)
end

local function filename()
  local fname = vim.fn.expand "%:t"
  if fname == "" then
    return ""
  end
  return fname .. " "
end

local function filetype()
  local filetype = vim.opt.filetype:get()

  local map = {
    help = " 󰋗 HELP",
    netrw = "  NETRW",
    markdown = "  MARKDOWN",
    org = "  ORG",
    text = " 󰀬 TEXT",
    sh = "  SH",
    conf = "  CONF",
    css = "  CSS",
    lua = " 󰢱 LUA",
    python = " 󰌠 PYTHON",
    rust = " 󱘗 RUST",
    php = " 󰌟 PHP",
    zig = "  ZIG",
    typescript = " 󰛦 TYPESCRIPT",
    typescriptreact = " 󰛦 TYPESCRIPT (react)",
    javascript = " 󰌞 JAVASCRIPT",
    javascriptreact = " 󰌞 JAVASCRIPT (react)"
  }

  local result = map[filetype] or string.upper(filetype)

  return result
end

local function lineinfo()
  if vim.bo.filetype == "alpha" then
    return ""
  end
  return " %l:%c "
end

Statusline = {}

Statusline.active = function()
  return table.concat {
    "%#Statusline#",
    update_mode_colors(),
    mode(),
    "%#StatusBG# ",
    filepath(),
    filename(),
    "%=%#StatusLineExtra#",
    filetype(),
    lineinfo(),
  }
end

function Statusline.inactive()
  return table.concat {
    "%#StatusBG# ",
    filepath(),
    filename(),
  }
end

function Statusline.short()
  return "%#StatusLineNC#   NvimTree"
end

api.nvim_exec([[
  augroup Statusline
  au!
  au WinEnter,BufEnter * setlocal statusline=%!v:lua.Statusline.active()
  au WinLeave,BufLeave * setlocal statusline=%!v:lua.Statusline.inactive()
  au WinEnter,BufEnter,FileType NvimTree setlocal statusline=%!v:lua.Statusline.short()
  augroup END
]], false)

-- OPTIONS
local o = vim.o
local cmd = vim.cmd
local opt = vim.opt
local api = vim.api

-- Color Scheme
o.background = "dark"
cmd("colorscheme tokyonight")

-- Transparency
api.nvim_set_hl(0, "Normal", { bg = "none" })
api.nvim_set_hl(0, "NormalNC", { bg = "none" })
api.nvim_set_hl(0, "EndOfBuffer", { bg = "none" })

-- Tabline
-- Based on https://www.rahuljuliato.com/posts/nvim-tabline
api.nvim_set_hl(0, "TabLine", { bg = "NONE", fg = "#24283b" })
api.nvim_set_hl(0, "TabLineFill", { bg = "NONE" })
api.nvim_set_hl(0, "TabLinePillActiveLeft", { fg = "#7aa2f7", bg = "#1a1b26" })
api.nvim_set_hl(0, "TabLinePillActiveText", { fg = "#1a1b26", bg = "#7aa2f7" })
api.nvim_set_hl(0, "TabLinePillActiveRight", { fg = "#7aa2f7", bg = "#1a1b26" })
api.nvim_set_hl(0, "TabLinePillInactiveLeft", { fg = "#414868", bg = "#1a1b26" })
api.nvim_set_hl(0, "TabLinePillInactiveText", { fg = "#1a1b26", bg = "#414868" })
api.nvim_set_hl(0, "TabLinePillInactiveRight", { fg = "#414868", bg = "#1a1b26" })

function _G.PillTabline()
	local s = ""
	local tabs = vim.api.nvim_list_tabpages()
	local current = vim.api.nvim_get_current_tabpage()

	for i, tab in ipairs(tabs) do
		local is_active = (tab == current)
		local hl_text = is_active and "%#TabLinePillActiveText#" or "%#TabLinePillInactiveText#"
		s = s .. hl_text .. " " .. i .. " "
		s = s .. "%#TabLine# "
	end

	return s
end

o.tabline = "%!v:lua.PillTabline()"
opt.showtabline = 2 -- Always show tabline (0=never, 1=when multiple tabs, 2=always)

-- Statusline
-- Customized, based on https://nuxsh.is-a.dev/blog/custom-nvim-statusline.html
api.nvim_set_hl(0, "StatusBG", { bg = "#1a1b26", fg = "#a9b1d6" })
api.nvim_set_hl(0, "StatusLineExtra", { bg = "#7aa2f7", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatusLineAccent", { bg = "#7aa2f7", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatuslineInsertAccent", { bg = "#9ece6a", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatuslineVisualAccent", { bg = "#e0af68", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatuslineCmdLineAccent", { bg = "#f7768e", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatuslineReplaceAccent", { bg = "#bb9af7", fg = "#1a1b26" })
api.nvim_set_hl(0, "StatuslineTerminalAccent", { bg = "#7dcfff", fg = "#1a1b26" })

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
	local fpath = vim.fn.fnamemodify(vim.fn.expand("%"), ":~:.:h")
	if fpath == "" or fpath == "." then
		return " "
	end

	return string.format(" %%<%s/", fpath)
end

local function filename()
	local fname = vim.fn.expand("%:t")
	if fname == "" then
		return ""
	end
	return fname .. " "
end

local function filetype()
	local filetype = vim.opt.filetype:get()

	local map = {
		conf = "  CONF",
		css = "  CSS",
		fzf = " 󱁴 FZF",
		help = " 󰋗 HELP",
		javascript = " 󰌞 JAVASCRIPT",
		javascriptreact = " 󰌞 JAVASCRIPT (react)",
		json = " 󰘦 JSON",
		jsonc = " 󰘦 JSONC",
		lisp = "  LISP",
		lua = " 󰢱 LUA",
		markdown = "  MARKDOWN",
		netrw = "  NETRW",
		nix = " 󱄅 NIX",
		org = "  ORG",
		orgagenda = "  ORG",
		php = " 󰌟 PHP",
		python = " 󰌠 PYTHON",
		rust = " 󱘗 RUST",
		sh = "  SH",
		term = "  TERM",
		text = " 󰀬 TEXT",
		toggleterm = "  TERM",
		toml = "  TOML",
		typescript = " 󰛦 TYPESCRIPT",
		typescriptreact = " 󰛦 TYPESCRIPT (react)",
		yaml = "  YAML",
		zig = "  ZIG",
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
	return table.concat({
		"%#Statusline#",
		update_mode_colors(),
		mode(),
		"%#StatusBG# ",
		filepath(),
		filename(),
		"%=%#StatusLineExtra#",
		filetype(),
		lineinfo(),
	})
end

function Statusline.inactive()
	return table.concat({
		"%#StatusBG# ",
		filepath(),
		filename(),
	})
end

function Statusline.short()
	return "%#StatusLineNC#   NvimTree"
end

api.nvim_exec(
	[[
  augroup Statusline
  au!
  au WinEnter,BufEnter * setlocal statusline=%!v:lua.Statusline.active()
  au WinLeave,BufLeave * setlocal statusline=%!v:lua.Statusline.inactive()
  au WinEnter,BufEnter,FileType NvimTree setlocal statusline=%!v:lua.Statusline.short()
  augroup END
]],
	false
)

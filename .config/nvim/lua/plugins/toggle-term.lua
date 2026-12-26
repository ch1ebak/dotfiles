return {
	"akinsho/toggleterm.nvim",
	version = "*",
	opts = {
		direction = "horizontal",
	},
	keys = {
		{
			"<leader>pt",
			":ToggleTerm<CR>",
			desc = "[Conform] Format Buffer",
		},
	},
}

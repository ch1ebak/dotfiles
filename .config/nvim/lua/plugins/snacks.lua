return {
	"folke/snacks.nvim",
	priority = 1000,
	lazy = false,
	---@type snacks.Config
	opts = {
		bigfile = { enabled = true },
		image = { enabled = true },
		notifier = { enabled = true },
		quickfile = { enabled = true },
		indent = {
			enabled = true,
			animate = { enabled = false },
		},
	},
}

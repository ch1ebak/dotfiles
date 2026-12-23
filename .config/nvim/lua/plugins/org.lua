return {
	"nvim-orgmode/orgmode",
	event = "VeryLazy",
	opts = {
		org_agenda_files = "~/Dokumenty/notatki/**/*",
		org_default_notes_file = "~/Dokumenty/notatki/agenda-taski.org",
	},
	keys = {
		{ "<leader>pa", "<cmd>Org agenda<CR>", desc = "[Org] Agenda" },
		{ "<leader>px", "<cmd>Org capture<CR>", desc = "[Org] Capture" },
	},
}

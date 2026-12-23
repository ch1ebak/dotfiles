return {
  "sindrets/diffview.nvim",
  cond = has_git,
  cmd = { "DiffviewOpen", "DiffviewFileHistory" },
  keys = {
    { "<leader>md", "<cmd>DiffviewOpen<CR>", desc = "[DiffView] Open" },
  },
}

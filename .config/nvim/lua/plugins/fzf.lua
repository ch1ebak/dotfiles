return {
  "ibhagwan/fzf-lua",
  dependencies = { "nvim-tree/nvim-web-devicons" },
  opts = {},
  keys = {
    { "<leader><space>", "<cmd>lua FzfLua.files()<CR>",                                desc = "[fzf-lua] Files" },
    { "<leader>,",       "<cmd>lua FzfLua.buffers()<CR>",                              desc = "[fzf-lua] Buffers" },
    { "<leader>.",       "<cmd>lua FzfLua.files()<CR>",                                desc = "[fzf-lua] Files" },
    { "<leader>/",       "<cmd>lua FzfLua.blines()<CR>",                               desc = "[fzf-lua] Lines" },
    { "<leader>?",       "<cmd>lua FzfLua.live_grep()<CR>",                            desc = "[fzf-lua] Grep" },

    { "<leader>fr",      "<cmd>lua FzfLua.history()<CR>",                              desc = "[fzf-lua] Recent Files" },
    { "<leader>fp",      "<cmd>lua FzfLua.files({ cwd = '~/.config/nvim' })<CR>",      desc = "[fzf-lua] Neovim Config" },
    { "<leader>fn",      "<cmd>lua FzfLua.files({ cwd = '~/Dokumenty/notatki' })<CR>", desc = "[fzf-lua] Notes" },

    { "<leader>tu",      "<cmd>lua FzfLua.undotree()<CR>",                             desc = "[fzf-lua] Undo Tree" },
  },
}

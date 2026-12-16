vim.g.mapleader = ","

local opt = vim.opt
opt.expandtab = true
opt.tabstop = 4
opt.shiftwidth = 4
opt.softtabstop = -1
opt.smartindent = true
opt.ignorecase = true
opt.smartcase = true
opt.scrolloff = 7
opt.linebreak = true
opt.showmatch = true
opt.timeoutlen = 500
opt.number = true
vim.cmd.colorscheme("desert")

local map = vim.keymap.set
map("n", "<leader>w", "<Cmd>write<CR>", { desc = "Save file" })
map("n", "<leader>pp", "<Cmd>set paste!<CR>", { desc = "Toggle paste mode" })
map("n", "<Space>", "/")
map("n", "<C-Space>", "?")
map("n", "<leader><CR>", "<Cmd>nohlsearch<CR>", { desc = "Clear search highlights" })
map("n", "0", "^")

for _, key in ipairs({ "h", "j", "k", "l" }) do
  map("n", "<C-" .. key .. ">", "<C-w>" .. key)
end
map("n", "<leader>h", "<Cmd>bprevious<CR>", { desc = "Previous buffer" })
map("n", "<leader>l", "<Cmd>bnext<CR>", { desc = "Next buffer" })
map("n", "<leader>bd", "<Cmd>bdelete<CR>", { desc = "Close buffer" })
map("n", "<leader>tn", "<Cmd>tabnew<CR>", { desc = "New tab" })
map("n", "<leader>tc", "<Cmd>tabclose<CR>", { desc = "Close tab" })
map("n", "<leader>to", "<Cmd>tabonly<CR>", { desc = "Close other tabs" })
map("n", "<leader>t<leader>", "<Cmd>tabnext<CR>", { desc = "Next tab" })

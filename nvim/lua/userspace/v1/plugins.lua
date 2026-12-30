---@param specs table<string, string>
local function pack_build_initialize(specs)
    vim.api.nvim_create_autocmd("PackChanged", {
        callback = function(ev)
            local name = ev.data.spec.name
            local kind = ev.data.kind
            
            if kind == 'install' or kind == 'update' then
                if specs[name] ~= nil then
                    vim.system({ "sh", "-c", specs[name] }, {
                        cwd = ev.data.path,
                    }):wait()
                end
            end
        end,
    })
end

---@class InnerPluginSpec
---@field name string
---@field src string
---@field build? string
---@field condition? function
---@field version? vim.version.VersionRange | string
---@field config? function

---@class InnerPluginData
---@field spec {data: InnerPluginSpec, src: string, name: string}

---@param plug_data InnerPluginData
local function _load(plug_data)
    local maybe_load = (plug_data.spec.data or {}).condition
    if vim.is_callable(maybe_load) then
        if maybe_load() then vim.cmd.packadd(plug_data.spec.name) else return end
    else
        vim.cmd.packadd(plug_data.spec.name)
    end
    local maybe_config = (plug_data.spec.data or {}).config
    if vim.is_callable(maybe_config) then maybe_config() end
end

---@param all (InnerPluginSpec | string)[]
local function pack_add(all)
    local github_prefix = "https://github.com/"
    local plugins = {}
    ---@type table<string, string>
    local init_specs = {}
    for _, plugin in ipairs(all) do
        if type(plugin) == 'table' then
            local spec = vim.deepcopy(plugin)
            spec.src = github_prefix .. spec.src
            spec.data = vim.deepcopy(spec)
            table.insert(plugins, spec)
            
            if spec.build then
                init_specs[spec.name] = spec.build
            end
        else
            plugin = github_prefix .. plugin
            table.insert(plugins, plugin)
        end
    end
    pack_build_initialize(init_specs)
    vim.pack.add(plugins, { load = _load, confirm = false })
end

---@param plugin InnerPluginSpec
---@param enabled boolean
---@return InnerPluginSpec
local function colorscheme(plugin, enabled)
    if enabled and not vim.is_callable(plugin.config) then
        plugin.config = function ()
            vim.cmd("colorscheme " .. plugin.name)
        end
    end
    return plugin
end

pack_add({
    "nvim-lua/plenary.nvim",
    "debdutdeb/chaos.nvim",
    -- TREESITTER
    {
        src = 'nvim-treesitter/nvim-treesitter', 
        name = 'treesitter',
        version = '8b98b4470eb326f1c7b50dae79f8c963568e5720' -- v0.10.0 is over a year old, let's just walk a core plugin commits by hand
    },
    -- allow plain pinning
    -- FIXME: this isn't working, nvim-treesitter.query is not found or something
    -- "nvim-treesitter/nvim-treesitter-refactor",
    "nvim-treesitter/nvim-treesitter-context",
    -- FIXME: also failing
    -- "nvim-treesitter/playground",
    "windwp/nvim-ts-autotag",
    "ray-x/lsp_signature.nvim", -- TODO: add filestypes-that-need-code-things
    

    -- TELESCOPE
   "nvim-telescope/telescope.nvim",
   { src = "nvim-telescope/telescope-fzf-native.nvim", name = "telescope-fzf-native", build = "cmake -S. -Bbuild -DCMAKE_BUILD_TYPE=Release && cmake --build build --config Release && cmake --install build --prefix build" },
   
   -- co,pletions
	{ src = "saghen/blink.cmp", version = "bae4bae0eedd1fa55f34b685862e94a222d5c6f8", name = "blinkcmp" },
    { src = "rafamadriz/friendly-snippets", build = "make install_jsregexp" , name = "snippets", version = "572f5660cf05f8cd8834e096d7b4c921ba18e175" },
    
    {
        src = "debdutdeb/nvim-fzf",
        name = "mine-fzf",
        condition = function ()
            local loaded, _ = pcall(require, 'telescope')
            return not loaded
        end
    },
    
    --lsp
    "neovim/nvim-lspconfig",
    "folke/neodev.nvim",
    -- Schema information
    "b0o/SchemaStore.nvim",
    
	"nvimtools/none-ls.nvim",
	"nvimtools/none-ls-extras.nvim",

    { src = "folke/persistence.nvim", name = "persistence", condition = function ()
        return vim.g.vscode == nil
    end },
    
    -- FIXME(api_level=14): BufLeave Autocommands for "*": Vim(append):Lua callback: Vim:E474: Error while dumping encode_tv2json() argument, key 'refresh_projects_b4update': attempt to dump
    --  function reference
    -- stack traceback:
    --         [C]: in function 'json_encode'
    --         ...are/nvim/site/pack/core/opt/harpoon/lua/harpoon/init.lua:174: in function 'save'
    --         ...are/nvim/site/pack/core/opt/harpoon/lua/harpoon/mark.lua:18: in function 'emit_changed'
    --         ...are/nvim/site/pack/core/opt/harpoon/lua/harpoon/mark.lua:281: in function 'store_offset'
    --         ...are/nvim/site/pack/core/opt/harpoon/lua/harpoon/init.lua:20: in function <...are/nvim/site/pack/core/opt/harpoon/lua/harpoon/init.lua:19>
    --         [C]: at 0x0102e157b4
    --         [C]: in function 'pcall'
    --         .../share/nvim/site/pack/core/opt/oil.nvim/lua/oil/init.lua:768: in function 'callback'
    --         ...m/site/pack/core/opt/oil.nvim/lua/oil/adapters/files.lua:279: in function ''
    --         vim/_core/editor.lua: in function <vim/_core/editor.lua:0>
    -- "ThePrimeagen/harpoon",
	'stevearc/oil.nvim',
	"aserowy/tmux.nvim",
    "tpope/vim-abolish",
    
    {
        src = "tpope/vim-fugitive",
        name = "fugitive",
		condition = function()
			local ok, git = pcall(require, "chaos.git_handlers")
			if not ok then return false end
			return git.is_git_worktree()
			--[[ return #vim.fs.find('.git',
				{ upward = true, type = 'directory', limit = 1, stop = vim.uv.os_homedir(), path = vim.fs.dirname(vim
				.api.nvim_buf_get_name(0)), }) == 1 ]]
		end,
    },
	{
		src = "lewis6991/gitsigns.nvim",
        name = "gitsigns",
		condition = function()
			local ok, git = pcall(require, "chaos.git_handlers")
			if not ok then return false end
			return git.is_git_worktree()
		end,
	},
    {
        src = "kylechui/nvim-surround",
        version = "v2.1.1",
        name = "surround",
    },
	"esmuellert/codediff.nvim",

    
	colorscheme({ src = 'savq/melange-nvim', name = "melange", }, false),
	colorscheme({ src = 'JoosepAlviste/palenightfall.nvim', name = "palenightfall", config = function()
        require 'palenightfall'.setup { transparent = true }
    end, condition = function ()
        return false
    end }, false),
	colorscheme({
		src = "HoNamDuong/hybrid.nvim",
        name = "hybrid",
	}, false),
	{ src = "folke/tokyonight.nvim", name = "tokyonight-night", config = function()
		require 'tokyonight'.setup {
			comments = { italic = true },
		}
		vim.cmd.colorscheme "tokyonight-day"
	end,
	},

	"folke/snacks.nvim",
	"coder/claudecode.nvim",

	{ src = "folke/todo-comments.nvim", name = "todocomments", config = function() 
		require "todo-comments".setup {
		  gui_style = {
			fg = "NONE",
			bg = "BOLD",
		  },
		  
		  keywords = {
			FIX = { icon = "", color = "error", alt = { "FIXME", "BUG", "FIXIT", "ISSUE" } },
			TODO = { icon = "", color = "info" },
			HACK = { icon = "", color = "warning" },
			WARN = { icon = "", color = "warning", alt = { "WARNING", "XXX" } },
			PERF = { icon = "", color = "default", alt = { "OPTIMIZE", "PERFORMANCE", "OPTIM" } },
			NOTE = { icon = "", color = "hint", alt = { "INFO" } },
			TEST = { icon = "", color = "test", alt = { "TESTING", "PASSED", "FAILED", "TESTCASE" } },
			
			-- Custom tags (also without icons)
			REVIEW = { icon = "", color = "info" },
			IMPORTANT = { icon = "", color = "error", alt = { "URGENT", "VIP" } },
		  },
		}
	end, },

	{
		src = "hedyhli/markdown-toc.nvim",
		config = function()
			require "mtoc".setup {
				--copied from their docs
				headings = {
				-- Include headings before the ToC (or current line for `:Mtoc insert`).
				-- Setting to true will include headings that are defined before the ToC
				-- position to be included in the ToC.
				before_toc = false,
			  },

			  -- Table or boolean. Set to true to use these defaults, set to false to disable completely.
			  -- Fences are needed for the update/remove commands, otherwise you can
			  -- manually select ToC and run update.
			  fences = {
				enabled = true,
				-- These fence texts are wrapped within "<!-- % -->", where the '%' is
				-- substituted with the text.
				start_text = "mtoc-start",
				end_text = "mtoc-end"
				-- An empty line is inserted on top and below the ToC list before the being
				-- wrapped with the fence texts, same as vim-markdown-toc.
			  },

			  -- Enable auto-update of the ToC (if fences found) on buffer save
			  auto_update = true,

			  toc_list = {
				-- string or list of strings (for cycling)
				-- If cycle_markers = false and markers is a list, only the first is used.
				-- You can set to '1.' to use a automatically numbered list for ToC (if
				-- your markdown render supports it).
				-- markers = '*',
				-- cycle_markers = false,
				-- Example config for cycling markers:
				markers = {'*', '+', '-'},
				cycle_markers = true,
			  },
			}
		end,
	},
	"Julian/lean.nvim",
})

require("chaos").setup_commands()

--require("nvim-treesitter.config").setup(compat:require("treesitter"))
compat:require("treesitter").setup()
compat:require("treesitter_context")

compat:require("telescope")

compat:require "completions"

compat:require 'lsp'
compat:require 'null-ls'
compat:require 'persistence'
-- compat:require'harpoon'
compat:require'oil'
compat:require'tmux'

compat:require'git'

require "claudecode".setup {}

compat:require 'lean'

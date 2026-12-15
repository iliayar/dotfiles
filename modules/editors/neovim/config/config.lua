local nixcfg = require("config.nix")

vim.g.mapleader = " "

vim.opt.number = true
vim.opt.rnu = true
vim.opt.clipboard = "unnamedplus"
vim.opt.formatoptions = { n = true, j = true, t = true }

vim.opt.softtabstop = 4
vim.opt.tabstop = 4
vim.opt.shiftwidth = 4
vim.opt.expandtab = true

vim.opt.listchars["tab"] = "→"

vim.opt.scrolloff = 10

vim.opt.termguicolors = true

vim.opt.conceallevel = 1

vim.opt.undofile = true

vim.keymap.set("n", "<Esc>", "<Cmd>noh<CR>")

vim.api.nvim_create_augroup("UserGroup", {})


local function border(hl_name)
    return {
        { "┌", hl_name },
        { "─", hl_name },
        { "┐", hl_name },
        { "│", hl_name },
        { "┘", hl_name },
        { "─", hl_name },
        { "└", hl_name },
        { "│", hl_name },
    }
end

if nixcfg.codeStats.enable then
    require("codestats-nvim").setup({
        token = nixcfg.codeStats.key,
    })
end

if nixcfg.misc.enable then
    require("nvim-surround").setup({})
    require("hop").setup({})
    require("nvim-web-devicons").setup()
    require("gitsigns").setup()
    require("git-conflict").setup()
    require("Comment").setup({
        mappings = {
            basic = false,
            extra = false,
        },
    })
    require("direnv").setup({})

    local commentApi = require("Comment.api")

    local esc = vim.api.nvim_replace_termcodes("<ESC>", true, false, true)

    vim.keymap.set("x", "<Leader>cl", function()
        vim.api.nvim_feedkeys(esc, "nx", false)
        commentApi.toggle.linewise(vim.fn.visualmode())
    end)

    local hop = require("hop")

    vim.keymap.set("", "<Leader>gs", function()
        hop.hint_patterns({})
    end, {})

    vim.keymap.set("", "<Leader>gl", function()
        hop.hint_lines({})
    end, {})

    vim.keymap.set("", "<Leader>wd", function()
        local winid = vim.api.nvim_get_current_win()
        vim.api.nvim_win_close(winid, false)
    end)

    if nixcfg.picker.t == "telescope" then
        local telescope = require("telescope")
        local trouble = require("trouble.sources.telescope")
        local actions = require("telescope.actions")
        local lga_actions = require("telescope-live-grep-args.actions")

        telescope.setup({
            defaults = {
                color_devicons = true,
                mappings = {
                    i = {
                        ["<C-t>"] = trouble.open,
                        ["<C-S-o>"] = require("telescope.actions.layout").toggle_preview,
                    },
                    n = { ["<C-t>"] = trouble.open },
                },
                layout_strategy = "flex",
                preview = {
                    hide_on_startup = true,
                },
            },
            pickers = {
                buffers = {
                    mappings = {
                        i = {
                            ["<C-d>"] = actions.delete_buffer + actions.move_to_top,
                        },
                    },
                },
            },
            extensions = {
                ["ui-select"] = {
                    require("telescope.themes").get_dropdown({}),
                },
                ["live_grep_args"] = {
                    auto_quoting = true,
                    mappings = {
                        i = {
                            ["<C-k>"] = lga_actions.quote_prompt(),
                            ["<C-i>"] = lga_actions.quote_prompt({ postfix = " --iglob " }),
                            ["<C-space>"] = lga_actions.to_fuzzy_refine,
                        },
                    },
                },
            },
        })

        telescope.load_extension("fzf")
        telescope.load_extension("file_browser")
        telescope.load_extension("ui-select")
        telescope.load_extension("lines")
        telescope.load_extension("live_grep_args")

        local builtin = require("telescope.builtin")

        vim.keymap.set("n", "<Leader>ff", function()
            require("telescope").extensions.file_browser.file_browser({
                cwd_to_path = true,
                path = "%:p:h",
            })
        end, {})
        vim.keymap.set("n", "<Leader>fr", function()
            telescope.extensions.live_grep_args.live_grep_args()
        end, {})
        vim.keymap.set("n", "<Leader>fg", builtin.find_files, {})
        vim.keymap.set("n", "<Leader>bf", function()
            builtin.buffers({
                sort_lastused = true,
                ignore_current_buffer = true,
            })
        end, {})
        vim.keymap.set("n", "<Leader>fl", function()
            require("telescope").extensions.lines.lines()
        end, {})
    elseif nixcfg.picker.t == "snacks" then
        local trouble = require("trouble.sources.snacks")
        local yazi = require("yazi")
        local Snacks = require("snacks")
        Snacks.setup({
            picker = {
                actions = trouble.actions,
                win = {
                    input = {
                        keys = {
                            ["<C-t>"] = trouble.open,
                        },
                    },
                },
                layout = {
                    preset = "ivy",
                    preview = "main",
                },
                ui_select = true,
            },
        })

        yazi.setup({})

        vim.keymap.set("n", "<Leader>ff", function()
            yazi.yazi()
        end, {})
        vim.keymap.set("n", "<Leader>fF", function()
            yazi.yazi(nil, vim.fn.getcwd())
        end, {})
        vim.keymap.set("n", "<Leader>fr", Snacks.picker.grep, {})
        vim.keymap.set("n", "<Leader>fg", Snacks.picker.files, {})
        vim.keymap.set("n", "<Leader>bf", function()
            -- NOTE: Insanely stupid. Preview causes the buffer to be "used",
            -- so sorting doesn't work. And they refuse to fix it
            -- Snacks.picker.buffers({
            -- 	sort_lastused = false,
            -- 	current = false,
            -- 	layout = {
            -- 		preset = "ivy",
            --      -- Doesn't work?
            -- 		preview = nil,
            -- 	},
            -- })
            Snacks.picker.smart({
                title = "Buffers",
                multi = false,
                finder = "buffers",
                current = false,
                win = {
                    input = {
                        keys = {
                            ["<C-d>"] = { "bufdelete", mode = { "n", "i" } },
                        }
                    }
                }
            })
        end, {})
    end

    vim.keymap.set("n", "<Leader>ot", function()
        require("trouble").open()
    end)

    require("neogit").setup({})

    local neogit = require("neogit")
    vim.keymap.set("n", "<Leader>og", function()
        neogit.open()
    end)

    require("config.linters").setup()
    local linters_by_ft = {}

    if nixcfg.langProtobuf.enable then
        linters_by_ft["proto"] = { "proto_api_linter" }
    end

    if nixcfg.langPython.enable then
        linters_by_ft["python"] = { "ruff" }
    end

    if nixcfg.langMarkdown.enable then
        linters_by_ft["markdown"] = { "markdownlint" }
    end

    require("lint").linters_by_ft = linters_by_ft

    vim.api.nvim_create_autocmd({ "BufWritePost" }, {
        callback = function()
            require("lint").try_lint()
        end,
    })

    local harpoon_mark = require("harpoon.mark")
    local harpoon_ui = require("harpoon.ui")
    vim.keymap.set("n", "<Leader>hh", harpoon_ui.toggle_quick_menu)
    vim.keymap.set("n", "<Leader>ha", harpoon_mark.add_file)
    vim.keymap.set("n", "<Leader>j", harpoon_ui.nav_next)
    vim.keymap.set("n", "<Leader>k", harpoon_ui.nav_prev)
    for i = 1, 10 do
        local key = ""
        if i == 10 then
            key = "0"
        else
            key = tostring(i)
        end
        -- FIXME: Why <Leader>N is bad?
        vim.keymap.set("n", "<Leader>" .. key, function()
            harpoon_ui.nav_file(i)
        end)
    end
end

if nixcfg.exp.enable then
    require("nvim-exp").setup()
    require("nvim-rlalr").setup()
end

if nixcfg.langMarkdown.enable then
    require('render-markdown').setup({
        enabled = false,
    })
    require("aztex").setup({
        enabled = false,
        inline_enable = true,
        cmp_enabled = true,
        custom_symbols = {
            emdash = "—",
        },
    })
    require("cmp").register_source("aztex", require("aztex.cmp").new())
end

if nixcfg.codeMisc.enable then
    -- FIXME: Is it gone?
    -- local treesitterConfig = {
    -- 	highlight = {
    -- 		enable = true,
    -- 		additional_vim_regex_highlighting = { "markdown" },
    -- 	},
    -- 	ensure_installed = {},
    -- }
    --
    -- if nixcfg.orgmode.enable then
    -- 	-- require("orgmode").setup_ts_grammar()
    -- 	table.insert(treesitterConfig.highlight.additional_vim_regex_highlighting, "org")
    -- end
    --
    -- require("nvim-treesitter.configs").setup(treesitterConfig)

    require("treesitter-context").setup({
        enable = true,
        line_numbers = true,
        max_lines = 5,
        trim_scope = "outer",
        mode = "topline",
    })

    local formatters_by_ft = { form = {} }

    if nixcfg.langNix.enable then
        formatters_by_ft["nix"] = { "nixfmt" }
    end

    if nixcfg.langLua.enable then
        formatters_by_ft["lua"] = { "stylua" }
    end

    if nixcfg.langPython.enable then
        formatters_by_ft["python"] = { "black" }
    end

    if nixcfg.langOcaml.enable then
        formatters_by_ft["ocaml"] = { "ocamlformat" }
    end

    if nixcfg.langSql.enable then
        formatters_by_ft["sql"] = { "pg_format" }
    end

    if nixcfg.langLatex.enable then
        formatters_by_ft["latex"] = { "latexindent" }
    end

    if nixcfg.langCpp.enable then
        formatters_by_ft["cpp"] = { "clang-format" }
    end

    if nixcfg.langProtobuf.enable then
        formatters_by_ft["proto"] = { "buf" }
    end

    if nixcfg.langTypst.enable then
        local params = {
            dependencies_bin = {
                ["tinymist"] = "tinymist",
            },
        }
        if nixcfg.langTypst.remote then
            params.no_open = true
            params.host = nixcfg.langTypst.host
            params.data_plane_port = nixcfg.langTypst.dataPlanePort
            params.control_plane_port = nixcfg.langTypst.controlPlanePort
        elseif vim.env.HERDR_ENV == "1" then
            params.open_cmd = "terminal-browser open %s --split right"
        end
        require("typst-preview").setup(params)
    end

    if nixcfg.langJava.enable then
        formatters_by_ft["java"] = { "google-java-format" }
    end

    if nixcfg.langCangjie.enable then
        formatters_by_ft["cangjie"] = { "cjfmt" }
    end

    local conform = require("conform")
    conform.setup({
        formatters_by_ft = formatters_by_ft,
    })

    vim.keymap.set({ "n", "v" }, "<C-=>", function()
        conform.format()
    end)

    require("snippy").setup({
        mappings = {
            is = {
                ["<Tab>"] = "expand_or_advance",
            },
        },
    })

    local cmp = require("cmp")
    local snippy = require("snippy")

    local cmp_sources = {
        { name = "snippy" },
        { name = "buffer" },
    }

    if nixcfg.lsp.enable then
        table.insert(cmp_sources, {
            name = "nvim_lsp",
        })
    end

    if nixcfg.langMarkdown.enable then
        table.insert(cmp_sources, {
            name = "aztex",
        })
    end

    local cmpMapping = {
        ["<S-Tab>"] = cmp.mapping.confirm({ select = true })
    }

    cmp.setup({
        snippet = {
            expand = function(args)
                snippy.expand_snippet(args.body)
            end,
        },
        mapping = cmp.mapping.preset.insert(cmpMapping),
        window = {
            documentation = {
                border = border("CmpDocBorder"),
                winhighlight = "Normal:CmpDoc",
            },
        },
        sources = cmp.config.sources(cmp_sources),
    })
end

if nixcfg.prettyGruvbox.enable then
    require("gruvbox").setup({
        transparent_mode = true,
    })
    vim.cmd("colorscheme gruvbox")
elseif nixcfg.prettyAlabaster.enable then
    vim.cmd("colorscheme alabaster")
else
    vim.cmd("colorscheme monokai")
end

vim.api.nvim_create_autocmd({ "VimEnter" }, {
    command = "hi Normal guibg=NONE ctermbg=NONE",
})

if nixcfg.statusBar.enable then
    local params = {
        sections = {
            lualine_c = { "filename" },
            lualine_x = { "encoding", "fileformat", "filetype" },
        }
    }

    if nixcfg.lsp.enable then
        table.insert(params.sections.lualine_c, "lsp_progress")
    end

    if nixcfg.aiCompletion.enable then
        table.insert(params.sections.lualine_x, 1, { require("minuet.lualine") })
    end

    require("lualine").setup(params)
end

if nixcfg.todoComments.enable then
    require("todo-comments").setup({})
end

if nixcfg.lsp.enable then
    local trouble = require("trouble")

    local picker = nil
    if nixcfg.picker.t == "telescope" then
        picker = require("telescope.builtin")
    elseif nixcfg.picker.t == "snacks" then
        picker = require("snacks").picker
    end
    assert(picker)

    vim.keymap.set("n", "<Leader>sl", "<Cmd>lsp enable<CR>")
    vim.keymap.set("n", "<Leader>ss", "<Cmd>lsp stop<CR>")
    vim.keymap.set("n", "<Leader>sr", "<Cmd>lsp restart<CR>")

    vim.keymap.set({ "n", "i" }, "<C-e>", vim.diagnostic.open_float)
    vim.keymap.set("n", "<Leader>ste", function()
        trouble.open("workspace_diagnostics")
    end)
    vim.keymap.set("n", "<Leader>stl", function()
        trouble.open("loclist")
    end)
    vim.keymap.set("n", "<Leader>se", function()
        picker.diagnostics({})
    end)

    local handle_capabilities = function(client, bufnr)
        local opts = { buffer = bufnr }
        if client:supports_method("textDocument/formatting") then
            vim.keymap.set("n", "<C-=>", function()
                vim.lsp.buf.format({ async = true })
            end, opts)
            vim.keymap.set("v", "<C-=>", function()
                local start_pos = vim.api.nvim_buf_get_mark(0, "<")
                local end_pos = vim.api.nvim_buf_get_mark(0, ">")
                vim.lsp.buf.format({
                    range = { ["start"] = start_pos, ["end"] = end_pos },
                })
            end, opts)
        end
    end

    local on_attach = function(client, bufnr)
        vim.bo[bufnr].omnifunc = "v:lua.vim.lsp.omnifunc"

        local opts = { buffer = bufnr }
        vim.keymap.set("n", "gsD", vim.lsp.buf.declaration, opts)
        vim.keymap.set("n", "gsd", picker.lsp_definitions, opts)
        vim.keymap.set("n", "gsi", picker.lsp_implementations, opts)
        vim.keymap.set("n", "gsx", picker.lsp_references, opts)
        vim.keymap.set("n", "gst", picker.lsp_type_definitions, opts)
        vim.keymap.set("n", "<Leader>fs", picker.lsp_workspace_symbols, opts)
        vim.keymap.set("n", "K", function() vim.lsp.buf.hover { border = border("HoverDocBorder") } end, opts)
        vim.keymap.set("n", "<Leader>cr", vim.lsp.buf.rename, opts)
        vim.keymap.set({ "n", "v" }, "<Leader>ca", vim.lsp.buf.code_action, opts)
        vim.keymap.set({ "n", "i" }, "<C-k>",
            function() vim.lsp.buf.signature_help { border = border("SigHelpBorder") } end, opts)
        vim.keymap.set("n", "<Leader>swa", vim.lsp.buf.add_workspace_folder, opts)
        vim.keymap.set("n", "<Leader>swr", vim.lsp.buf.remove_workspace_folder, opts)
        vim.keymap.set("n", "<Leader>swl", function()
            print(vim.inspect(vim.lsp.buf.list_workspace_folders()))
        end, opts)

        handle_capabilities(client, bufnr)
    end

    local lsp_default_config = {
        capabilities = require("cmp_nvim_lsp").default_capabilities(),
        on_attach = on_attach,
    }

    vim.lsp.handlers['client/registerCapability'] = (function(overridden)
        return function(err, res, ctx)
            local result = overridden(err, res, ctx)
            local client = vim.lsp.get_client_by_id(ctx.client_id)
            if not client then
                return
            end
            for bufnr, _ in pairs(client.attached_buffers) do
                handle_capabilities(client, bufnr)
            end
            return result
        end
    end)(vim.lsp.handlers['client/registerCapability'])

    -- FIXME: Burn it with fire
    vim.lsp.config("tvm_ffi_navigator", { filetypes = {} })
    vim.lsp.config("angularls", { filetypes = {} })
    vim.lsp.config("tsgo", { filetypes = {} })
    vim.lsp.config("glint", { filetypes = {} })
    vim.lsp.config("gitlab_duo", { filetypes = {} })
    vim.lsp.config("sourcekit", { filetypes = {} })
    vim.lsp.config("ghcide", { filetypes = {} })

    if nixcfg.langRust.enable then
        local cfg = vim.deepcopy(lsp_default_config)
        cfg.settings = {
            ["rust-analyzer"] = {
                check = {
                    workspace = false,
                }
            }
        }

        vim.lsp.config("rust_analyzer", cfg)
        vim.lsp.enable("rust_analyzer")
    end

    if nixcfg.langZig.enable then
        vim.lsp.config("zls", lsp_default_config)
        vim.lsp.enable("zls")
    end

    if nixcfg.langTypescript.enable then
        vim.lsp.config("ts_ls", lsp_default_config)
        vim.lsp.enable("ts_ls")
    end

    if nixcfg.langNix.enable then
        vim.lsp.config("nixd", lsp_default_config)
    end

    if nixcfg.langLua.enable then
        vim.lsp.config("lua_ls", lsp_default_config)
        vim.lsp.enable("lua_ls")
    end

    if nixcfg.langGo.enable then
        vim.lsp.config("gopls", lsp_default_config)
        vim.lsp.enable("gopls")
    end

    if nixcfg.langPython.enable then
        vim.lsp.config("pyright", lsp_default_config)
    end

    if nixcfg.langOcaml.enable then
        vim.lsp.config("ocamllsp", lsp_default_config)
    end

    if nixcfg.langCpp.enable then
        local cfg = vim.deepcopy(lsp_default_config)

        if nixcfg.langCpp.lsp == "clangd" then
            if nixcfg.langCpp.command then
                cfg.cmd = nixcfg.langCpp.command
            end

            vim.lsp.config("clangd", cfg)
            vim.lsp.config("ccls", { filetypes = {} })
        end

        if nixcfg.langCpp.lsp == "ccls" then
            vim.lsp.config("ccls", cfg)
            vim.lsp.config("clangd", { filetypes = {} })
        end
    end

    if nixcfg.langTypst.enable then
        vim.lsp.config("tinymist", lsp_default_config)
    end

    if nixcfg.langHaskell.enable then
        vim.lsp.config("hls", lsp_default_config)
    end

    if nixcfg.langLean.enable then
        vim.lsp.config("leanls", lsp_default_config)
        require("lean").setup({
            mappings = true,
            abbreviations = {
                enable = true,
            },
        })
    end

    if nixcfg.langFSharp.enable then
        vim.lsp.config("fsautocomplete", lsp_default_config)
    end

    if nixcfg.langJava.enable then
        vim.lsp.config("jdtls", lsp_default_config)
    end

    if nixcfg.exp.enable then
        local util = require("lspconfig.util")
        vim.lsp.config("exp", vim.tbl_extend("force", lsp_default_config, {
            cmd = { "language_server" },
            filetypes = { "exp" },
            root_dir = util.root_pattern(".exp"),
            single_file_support = true,
        }))

        vim.lsp.config("rlalr", lsp_default_config)
    end

    if nixcfg.langCangjie.enable then
        local options = {
            settings = {
                cjls = {},
            },
        }
        if #nixcfg.langCangjie.linkedProjects ~= 0 then
            options.settings.cjls.linkedProjects = nixcfg.langCangjie.linkedProjects
        end
        vim.lsp.config('cjls', options)
    end

    local codebook_filetypes = vim.lsp.config["codebook"].filetypes
    vim.list_extend(codebook_filetypes, { "typst", "cangjie" })
    vim.lsp.config("codebook", vim.tbl_extend("force", lsp_default_config, {
        filetypes = codebook_filetypes,
    }))
    vim.lsp.enable("codebook")

    vim.opt.foldmethod = "manual"
    vim.opt.foldlevel = 99
    vim.opt.foldlevelstart = 99
    require("origami").setup {
        autoFold = {
            enabled = false,
        },
        foldKeymaps = {
            setup = false,
        }
    }
end

if nixcfg.obsidian.enable then
    require("obsidian").setup({
        workspaces = {
            {
                name = "notes",
                path = nixcfg.obsidian.path,
            },
        },
        legacy_commands = false,
    })

    vim.keymap.set("n", "<C-c>nf", "<Cmd>Obsidian quick_switch<CR>")
    vim.keymap.set("n", "<C-c>nr", "<Cmd>Obsidian search<CR>")
end

if nixcfg.orgmode.enable then
    require("orgmode").setup({
        org_agenda_files = { "~/org/**/*" },
        org_default_notes_file = "~/org/Notes.org",
    })
end

vim.api.nvim_create_autocmd("BufReadPost", {
    group = "UserGroup",
    callback = function(args)
        local valid_line = vim.fn.line([['"]]) >= 1 and vim.fn.line([['"]]) < vim.fn.line("$")
        local not_commit = vim.b[args.buf].filetype ~= "commit"

        if valid_line and not_commit then
            vim.cmd([[normal! g`"]])
        end
    end,
})

if nixcfg.linux and false then
    -- Disable for a while. Using wayland(
    vim.api.nvim_create_autocmd({ "VimLeave" }, {
        command = 'call system("xsel -ib", getreg("+"))',
    })
end

if nixcfg.agi.enable then
    local home = vim.fn.expand("$HOME")
    require("chatgpt").setup({
        api_key_cmd = "cat " .. home .. "/.chatgpt-key",
    })
end

if nixcfg.remote.enable then
    require("remote-nvim").setup()
end

if nixcfg.sonicpi.enable then
    require("sonicpi").setup({
        server_dir = "",
    })
end

if nixcfg.strudel.enable then
    local strudel = require("strudel")
    strudel.setup({
        update_on_save = true,
    })

    vim.keymap.set("n", "<Leader>sul", strudel.launch)
    vim.keymap.set("n", "<Leader>suq", strudel.quit)
    vim.keymap.set("n", "<Leader>sut", strudel.toggle)
    vim.keymap.set("n", "<Leader>suu", strudel.update)
    vim.keymap.set("n", "<Leader>sus", strudel.stop)
    vim.keymap.set("n", "<Leader>sub", strudel.set_buffer)
    vim.keymap.set("n", "<Leader>sux", strudel.execute)
end

if nixcfg.debugger.enable then
    local dap = require("dap")
    local command = "lldb-dap"
    if vim.loop.os_uname().sysname == "Darwin" then
        -- FIXME: Acquire using `xcrun -f lldb-dap`
        command = "/Library/Developer/CommandLineTools/usr/bin/lldb-dap"
    end
    dap.adapters.lldb = {
        type = "executable",
        command = command,
        name = "lldb",
    }

    vim.keymap.set("n", "<Leader>db", dap.toggle_breakpoint)
    vim.keymap.set("n", "<Leader>dB", function()
        vim.ui.select({ "string", "custom" }, {
            prompt = "Presets:",
            format_item = function(item)
                local mapping = {
                    ["string"] = "Compare std::string",
                    ["custom"] = "Custom",
                }
                return mapping[item]
            end,
        }, function(choice)
            if choice == "string" then
                vim.ui.input({ prompt = "std::string expression: " }, function(expr)
                    if not expr then
                        return
                    end
                    vim.ui.input({ prompt = "quoted string: " }, function(str)
                        if not str then
                            return
                        end
                        dap.toggle_breakpoint("(int)strcmp(" .. expr .. ".c_str(), " .. str .. ") == 0")
                    end)
                end)
            elseif choice == "custom" then
                vim.ui.input({ prompt = "Condition: " }, function(cond)
                    dap.toggle_breakpoint(cond)
                end)
            end
        end)
    end)
    vim.keymap.set("n", "<Leader>od", function()
        vim.cmd("DapViewToggle")
    end)
    vim.keymap.set("n", "<Leader>dc", dap.continue)
    vim.keymap.set("n", "<Leader>dn", dap.step_over)
    vim.keymap.set("n", "<Leader>ds", dap.step_into)
    vim.keymap.set("n", "<Leader>df", dap.step_out)
    vim.keymap.set("n", "<Leader>dk", dap.terminate)
    vim.keymap.set("n", "<Leader>du", dap.up)
    vim.keymap.set("n", "<Leader>dd", dap.down)
    vim.keymap.set("n", "<Leader>dC", dap.focus_frame)
    vim.keymap.set("n", "<Leader>d<CR>", dap.run_to_cursor)

    local dap_widgets = require("dap.ui.widgets")
    vim.keymap.set({ "n", "v" }, "<Leader>dH", function()
        dap_widgets.hover()
    end)
    vim.keymap.set({ "n", "v" }, "<Leader>dP", function()
        dap_widgets.preview()
    end)
    vim.keymap.set("n", "<Leader>dF", function()
        dap_widgets.centered_float(dap_widgets.frames)
    end)
    vim.keymap.set("n", "<Leader>dS", function()
        dap_widgets.centered_float(dap_widgets.scopes)
    end)

    if nixcfg.langCpp.enable then
        local cjcConfiguration = {
            name = "cjc",
            type = "lldb",
            request = "launch",
            program = function()
                local cangjieHome = os.getenv("CANGJIE_HOME")
                if not cangjieHome then
                    return "cjc"
                end

                local binDir = cangjieHome .. "/bin/"
                local cjcPath = binDir .. "cjc"

                if vim.fn.filereadable(binDir .. ".cjc-wrapped") == 1 then
                    -- cjc is wrapped for nix compatibility
                    cjcPath = binDir .. ".cjc-wrapped"
                end

                return cjcPath
            end,
            cwd = function()
                local dir = vim.fn.getcwd()
                local cjRoot = os.getenv("CJ_ROOT")
                if cjRoot then
                    local argsFile = cjRoot .. "/playground/debug_path"
                    dir = vim.fn.readfile(argsFile)[1]
                end
                return dir
            end,
            stopOnEntry = false,
            args = function()
                local args = {}

                local nixArgs = os.getenv("NIX_CJC_ARGS")
                if nixArgs then
                    for _, arg in ipairs(vim.split(nixArgs, " +")) do
                        table.insert(args, arg)
                    end
                end

                local cjRoot = os.getenv("CJ_ROOT")
                local additionalArgs = ""
                if cjRoot then
                    local argsFile = cjRoot .. "/playground/debug_args"
                    additionalArgs = vim.fn.readfile(argsFile)[1]
                else
                    additionalArgs = vim.fn.input("Args: ")
                end

                for _, arg in ipairs(vim.split(additionalArgs, " +")) do
                    table.insert(args, arg)
                end

                return args
            end,
        }
        dap.configurations.cpp = {
            cjcConfiguration,
        }
    end

    require("nvim-dap-virtual-text").setup({
        enabled = false,
        enabled_commands = true,
    })
    vim.keymap.set("n", "<Leader>dl", "<Cmd>DapVirtualTextToggle<CR>")

    require("dap-view").setup({})
end

if nixcfg.langCangjie.enable then
    require("cjexplore").setup({
        default_stages = { "macroexp", "genericinst" },
        default_stage = "macroexp",
    })
end

if nixcfg.aiCompletion.enable then
    local params = nixcfg.aiCompletion

    require("minuet").setup({
        provider = 'openai_compatible',
        request_timeout = 10,
        provider_options = {
            openai_compatible = {
                api_key = function() return params.apiKey end,
                end_point = params.endPoint .. "/chat/completions",
                model = params.model,
                name = params.name,
                optional = {
                    enable_thinking = false,
                },
            },
        },
        virtualtext = {
            auto_trigger_ft = {},
            keymap = {
                accept = '<C-CR>',
                accept_line = '<C-Down>',
                prev = '<C-Left>',
                next = '<C-Right>',
            },
        },
    })
end

if nixcfg.aiChat.enable then
    local params = nixcfg.aiChat

    require("avante").setup({
        input = {
            provider = "snacks",
        },
        provider = params.name,
        providers = {
            [params.name] = {
                __inherited_from = 'openai',
                endpoint = params.endPoint,
                model = params.model,
                api_key_name = 'cmd:echo ' .. params.apiKey,
            },
        },
    })
end

if nixcfg.aiACP.enable then
    require("agentic").setup({
        provider = "omp-acp",
        acp_providers = {
            ["omp-acp"] = {
                name = "Oh My Pi",
                command = "omp",
                args = { "acp" },
                env = {},
            },
        }
    })
end

if nixcfg.herdr.enable then
    local runtime = nixcfg.herdr.runtime
    if vim.fn.filereadable(runtime .. "/lua/herdr-rex-nvim/init.lua") == 1 then
        vim.opt.runtimepath:prepend(runtime)
        require("herdr-rex-nvim").setup({})
    end
end

if nixcfg.langViper.enable then
    require("viper").setup({})
end

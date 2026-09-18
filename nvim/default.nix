{ pkgs, ... }:
{
  programs.neovim = {
    enable = true;
    viAlias = true;
    vimAlias = true;
    vimdiffAlias = true;
    defaultEditor = true;
    withRuby = false;
    withPython3 = false;
    extraPackages = with pkgs; [ 
      xclip
      ripgrep
      fd
      (agda.withPackages [ agdaPackages.standard-library ])
      cornelis 
      # ghc
      haskellPackages.haskell-language-server
      haskellPackages.stylish-haskell
      # clang-tools
      # llvmPackages_15.libstdcxxClang
      llvmPackages.libllvm
      # llvmPackages.clangUseLLVM
      ruff
      ty
      # erlang-language-platform
      texliveSmall
      texlab
    ];
    initLua = ''
      vim.g.mapleader     = " "
      vim.opt.incsearch   = true
      vim.opt.tabstop     = 2
      vim.opt.softtabstop = 2
      vim.opt.shiftwidth  = 2
      vim.opt.expandtab   = true
      vim.opt.backup      = false
      vim.opt.swapfile    = false
      vim.opt.scrolloff   = 10
      vim.opt.mouse       = 'a'
      vim.opt.undofile    = true
      vim.opt.signcolumn  = 'yes'
      vim.opt.updatetime  = 250
      vim.opt.wrap        = false
      vim.opt.signcolumn  = 'no'
      vim.opt.colorcolumn = '120'
      vim.opt.list        = true
      vim.g.clipboard     = "osc52"

      vim.api.nvim_create_user_command("Codex", function()
        vim.cmd("terminal codex --no-alt-screen")
        vim.cmd("startinsert")
      end, { desc = "Launch Codex" })

      vim.keymap.set("t", "<C-ö>", [[<C-\><C-n>]], {
        desc = "Leave terminal mode",
      })
    '';
    plugins = /* with pkgs.vimPlugins;*/ [
      pkgs.vimPlugins.cmp-nvim-lsp
      pkgs.vimPlugins.cmp-buffer
      pkgs.vimPlugins.cmp-path
      pkgs.vimPlugins.cmp-cmdline

      {
        plugin = pkgs.vimPlugins.nvim-cmp;
        type = "lua";
        config = '' 
          local cmp = require("cmp")

          cmp.setup({
            snippet = {
              expand = function(args)
                vim.snippet.expand(args.body) 
              end,
            },
            window = {},
            mapping = cmp.mapping.preset.insert({
              ["<C-b>"] = cmp.mapping.scroll_docs(-4),
              ["<C-f>"] = cmp.mapping.scroll_docs(4),
              ["<C-Space>"] = cmp.mapping.complete(),
              ["<C-e>"] = cmp.mapping.abort(),
              ["<CR>"] = cmp.mapping.confirm({ select = true }), 
            }),
            sources = cmp.config.sources({
              { name = "nvim_lsp" },
            }, {
              { name = "buffer" },
            })
          })

          cmp.setup.cmdline({ "/", "?" }, {
            mapping = cmp.mapping.preset.cmdline(),
            sources = {
              { name = "buffer" }
            }
          })

          cmp.setup.cmdline(":", {
            mapping = cmp.mapping.preset.cmdline(),
            sources = cmp.config.sources({
              { name = "path" }
            }, {
              { name = "cmdline" }
            }),
            matching = { disallow_symbol_nonprefix_matching = false }
          })

          vim.keymap.set("n", "<C-y>", vim.diagnostic.open_float)
          vim.keymap.set("n", "K", vim.lsp.buf.hover)
          vim.keymap.set("n", "<Leader>g", vim.lsp.buf.declaration)
          vim.keymap.set("n", "<Leader>d", vim.lsp.buf.definition)
          vim.keymap.set("n", "<Leader>r", vim.lsp.buf.references)
          vim.keymap.set("n", "<Leader>a", vim.lsp.buf.code_action)
          vim.keymap.set("n", "<Leader>n", vim.lsp.buf.rename)
          vim.keymap.set("n", "<Leader>f", vim.lsp.buf.format)

          local capabilities = require("cmp_nvim_lsp").default_capabilities()

          vim.lsp.config("hls",
          {
            cmd = { "haskell-language-server-wrapper", "--lsp" },
            filetypes = { "haskell", "lhaskell", "cabal"},
            root_markers = {"hie.yaml", "stack.yaml", "cabal.project", "*.cabal", "package.yaml"},
            capabilities = capabilities,
            settings = {
              haskell = {
                formattingProvider = "stylish-haskell",
                cabalFormattingProvider = "cabal-fmt",
              },
            },
          })
          vim.lsp.enable("hls")

          vim.lsp.config("clangd", {
            cmd = { "clangd" },
            filetypes = { "c", "cpp"},
            root_markers = { "compile_commands.json" },
            capabilities = capabilities,
          })
          vim.lsp.enable("clangd")

          vim.lsp.config("ty", {
            cmd = { "ty", "server" },
            filetypes = { "python" },
            root_markers = { "ty.toml", "pyproject.toml", "setup.py", "setup.cfg", "requirements.txt", ".git" },
            capabilities = capabilities,
          })
          vim.lsp.enable("ty")

          vim.lsp.config("ruff", {
            cmd = { "ruff", "server" },
            filetypes = { "python" },
            root_markers = { "pyproject.toml", "ruff.toml", ".ruff.toml", ".git" },
            capabilities = capabilities,
            on_attach = function(client)
              client.server_capabilities.hoverProvider = false
            end,
          })
          vim.lsp.enable("ruff")

          --[[
          local capabilities = require("cmp_nvim_lsp").default_capabilities()
          require("lspconfig")["hls"].setup {
            capabilities = capabilities
          }

          -- require("lspconfig")["ccls"].setup {
          --   capabilities = capabilities,
          --   autostart = false,
          --   init_options = {
          --     compilationDatabaseDirectory = "product/build";
          --     index = {
          --       threads = 0;
          --     };
          --     clang = {
          --       excludeArgs = { "-frounding-math"} ;
          --     };
          --   }
          -- }

          require("lspconfig")["clangd"].setup {
            capabilities = capabilities,
            autostart = false
          }

          require("lspconfig")["elp"].setup {
            capabilities = capabilities,
            autostart = false
          }

          require("lspconfig")["texlab"].setup {
            capabilities = capabilities,
            autostart = false,
            settings =  {
              build = {
                args = { "-pdf", "-interaction=nonstopmode", "-synctex=1", "%f" },
                executable = "latexmk",
                forwardSearchAfter = false,
                onSave = false
              }
            } 
          }

          ]]--

        ''; 
      }
      {
        plugin = pkgs.vimPlugins.telescope-nvim;
        type = "lua";
        config = ''
          local builtin = require("telescope.builtin")
          vim.keymap.set("n", "<leader>ff", builtin.find_files, {})
          vim.keymap.set("n", "<leader>fg", builtin.live_grep, {})
          vim.keymap.set("n", "<leader>fb", builtin.buffers, {})
          vim.keymap.set("n", "<leader>fh", builtin.help_tags, {})
          vim.keymap.set("n", "<leader>fe", builtin.diagnostics, {})
        '';
      } 
      {
        plugin = pkgs.vimPlugins.cornelis;
        type = "lua";
        config = ''
          vim.g.cornelis_use_global_binary = 1;
          vim.g.cornelis_agda_prefix = "<c-l>";
          vim.g.cornelis_debug = true

          local opts = { noremap=true, silent=true }
          vim.cmd([[
            au BufRead,BufNewFile *.agda,*.lagda.* call AgdaFiletype()
            au QuitPre *.agda :CornelisCloseInfoWindows
            function! AgdaFiletype()
              nnoremap <buffer> <leader>l :CornelisLoad<CR>
              nnoremap <buffer> <leader>r :CornelisRefine<CR>
              nnoremap <buffer> <leader>m :CornelisMakeCase<CR>
              nnoremap <buffer> <leader>, :CornelisTypeContext<CR>
              nnoremap <buffer> <leader>. :CornelisTypeContextInfer<CR>
              nnoremap <buffer> <leader>i :CornelisInfer<CR>
              nnoremap <buffer> <leader>n :CornelisSolve<CR>
              nnoremap <buffer> <leader>a :CornelisAuto<CR>
              nnoremap <buffer> gd        :CornelisGoToDefinition<CR>
              nnoremap <buffer> <leader>k :CornelisPrevGoal<CR>
              nnoremap <buffer> <leader>j :CornelisNextGoal<CR>
              nnoremap <buffer> <C-A>     :CornelisInc<CR>
              nnoremap <buffer> <C-X>     :CornelisDec<CR>
              nnoremap <buffer> <leader>n :CornelisNormalize<CR>
              nnoremap <buffer> <leader>q :CornelisQuestionToMeta<CR>
            endfunction
            au BufWritePost *.agda,*.lagda.* execute "normal! :CornelisLoad\<CR>"
          ]])

        '';
      } 
      {
        plugin = pkgs.vimPlugins.papercolor-theme;
        type = "lua";
        config = '' 
          Colors = {
            GREY   = "#eeeeee",
            YELLOW = "#fdf6e3",
            WHITE  = "#ffffff",
          }

          local background_color = Colors.WHITE

          local colors_light = {
              color07                = {"#111111", "0"},
              color00                = {background_color, ""},
              cursor_fg              = {background_color, ""},
              cursorlinenr_bg        = {background_color, ""},
              linenumber_bg          = {background_color, ""},
              vertsplit_bg           = {background_color, ""},
              todo_bg                = {background_color, ""},
              visual_fg              = {background_color, ""},
              visual_fg              = {background_color, ""},
              tabline_inactive_fg    = {background_color, ""},
              buftabline_active_fg   = {background_color, ""},
              buftabline_inactive_fg = {background_color, ""},
          }

          vim.g.PaperColor_Theme_Options = { 
            theme = {
              default = {
                transparent_background = 0,
                override = colors_light,
                allow_bold = 1
              }
            },
            language = {
              haskell = {
                no_bold_types = 1
              }
            }
          } 
          vim.opt.termguicolors  = true
          vim.opt.background = "light"
          vim.cmd("colorscheme PaperColor")
          vim.cmd("syntax on")
        '';
      }
      {
        plugin = pkgs.vimPlugins.haskell-vim;
        type = "lua";
        config = ''
          vim.g.haskell_enable_quantification   = 0
          vim.g.haskell_enable_recursivedo      = 0
          vim.g.haskell_enable_arrowsyntax      = 0
          vim.g.haskell_enable_pattern_synonyms = 0
          vim.g.haskell_enable_typeroles        = 0
          vim.g.haskell_enable_static_pointers  = 0
          vim.g.haskell_backpack                = 0
          vim.g.haskell_classic_highlighting    = 0
          vim.g.haskell_ident_disable           = 1
        '';
      }
      (pkgs.vimPlugins.nvim-treesitter.withPlugins (p: with p; [ python lua c cpp glsl typst xml erlang hlsl llvm ruby ]))
      pkgs.vimPlugins.vim-smoothie
      pkgs.vimPlugins.typst-vim
    ];
  };
}

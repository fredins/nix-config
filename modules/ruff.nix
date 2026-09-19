{ config, lib, ... }:
let
  cfg = config.programs.ruff;
in
{
  config = lib.mkIf (cfg.enable && config.programs.neovim.enable) {
    programs.neovim = {
      extraPackages = lib.optional (cfg.package != null) cfg.package;
      initLua = lib.mkAfter ''
        local capabilities = vim.lsp.protocol.make_client_capabilities()
        local has_cmp, cmp_lsp = pcall(require, "cmp_nvim_lsp")
        if has_cmp then
          capabilities = cmp_lsp.default_capabilities(capabilities)
        end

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
      '';
    };
  };
}

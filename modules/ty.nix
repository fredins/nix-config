{ config, lib, ... }:
let
  cfg = config.programs.ty;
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

        vim.lsp.config("ty", {
          cmd = { "ty", "server" },
          filetypes = { "python" },
          root_markers = { "ty.toml", "pyproject.toml", "setup.py", "setup.cfg", "requirements.txt", ".git" },
          capabilities = capabilities,
        })
        vim.lsp.enable("ty")
      '';
    };
  };
}

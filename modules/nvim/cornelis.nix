{ config, lib, pkgs, ... }:
let
  enabled = config.programs.agda.enable && config.programs.neovim.enable;
in
{
  config = lib.mkIf enabled {

    programs.neovim.initLua = lib.mkBefore ''
      vim.g.cornelis_use_global_binary = 1
    '';

    programs.neovim.plugins = [
      {
        plugin = pkgs.vimPlugins.cornelis;
        type = "lua";
        config = ''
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
            au BufWritePost *.agda,*.lagda.* execute "normal! :CornelisLoad\\<CR>"
          ]])
        '';
      }
    ];
  };
}

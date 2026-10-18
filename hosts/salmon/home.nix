{ pkgs, ... }:
{
  imports = [
    ../../modules/agda.nix
    ../../modules/ty.nix
    ../../modules/ruff.nix
    ../../modules/nvim.nix
    ../../modules/xmonad/home-module.nix
  ];

  programs.agda.enable = true;
  programs.ty.enable = true;
  programs.ruff.enable = true;

  nixpkgs = {
    # You can add overlays here
    overlays = [ ];
    # Configure your nixpkgs instance
    config = {
      # Disable if you don't want unfree packages
      allowUnfree = true;
      # Workaround for https://github.com/nix-community/home-manager/issues/2942
      allowUnfreePredicate = (_: true);
    };
  };

  targets.genericLinux = {
    gpu.enable = true;
    enable = true;
  };

  nix = {
    package = pkgs.nix;
    settings.experimental-features = [ "nix-command" "flakes" ];
  };

  home = { 
    username = "fm";
    homeDirectory = "/home/fm";
    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.05";
    sessionVariables = {
      XDG_TERMINAL = "ghostty";
      TERMINAL = "ghostty";
    };
    packages = with pkgs; [ 
      lmodern
      inotify-tools
      keepassxc
      erlang
      erlang-language-platform
      texlive.combined.scheme-full
      ltex-ls
    ];
  };

  xdg.mimeApps = {
    enable = true;
    defaultApplications = {
      "text/html" = [ "firefox.desktop" ];
      "x-scheme-handler/http" = [ "firefox.desktop" ];
      "x-scheme-handler/https" = [ "firefox.desktop" ];
      "x-scheme-handler/about" = [ "firefox.desktop" ];
      "x-scheme-handler/unknown" = [ "firefox.desktop" ];
    };
  };

  programs.command-not-found.enable = true;
  programs.home-manager.enable = true;
  programs.git = {
    enable = true;
    userName = "fredins";
    userEmail = "fredin.martin@gmail.com";
    extraConfig = {
      pull.rebase = true;
    };
  };
  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
  };
  programs.bash = {
    enable = true;
    initExtra = ''export PS1="┌──[\w] \[\e[1m\]\$(git branch --show-current 2> /dev/null)\[\e[0m\]\n└─\[\e[1m\]λ\[\e[0m\] "'';
    historyControl = ["erasedups"];
    bashrcExtra = ''
      export EDITOR="nvim";
      export BROWSER="firefox"
      export PATH=$PATH:/home/fm/.ghcup/bin:/home/fm/.local/bin:/home/fm/.cabal/bin
      . /home/fm/.nix-profile/etc/profile.d/nix.sh
    '';
  };
  services.picom.enable = true;
  services.picom.shadow = true;
  services.picom.settings = {
    clip-shadow-above = "g:a:lxqt-panel";
  };

  manual.html.enable = true;

  # Nicely reload system units when changing configs
  systemd.user.startServices = "sd-switch";

}

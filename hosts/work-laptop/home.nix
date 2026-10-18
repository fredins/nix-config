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
    username = "marfre03";
    homeDirectory = "/home/marfre03";
    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.05";

    sessionVariables = {
      XDG_TERMINAL = "ghostty";
      TERMINAL = "ghostty";
      BROWSER = "firefox";
    };

    packages = with pkgs; [ 
      firefox
      ghc 
      haskellPackages.hoogle
      ncdu
      mosh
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

  programs.ghostty = {
    enable = true;
    settings = {
      command = "direct:/bin/bash --login";
      copy-on-select = "clipboard";
      mouse-hide-while-typing = true;
      window-decoration = false;
      font-family = "DejaVu Sans Mono";
      font-size = 11.0;

      background = "#ffffff";
      foreground = "#111111";
      cursor-color = "#444444";
      cursor-text = "#ffffff";
      palette = [
        "0=#ffffff"
        "1=#af0000"
        "2=#008700"
        "3=#5f8700"
        "4=#0087af"
        "5=#878787"
        "6=#005f87"
        "7=#444444"
        "8=#bcbcbc"
        "9=#d70000"
        "10=#d70087"
        "11=#8700af"
        "12=#d75f00"
        "13=#d75f00"
        "14=#005faf"
        "15=#005f87"
      ];
    };
  };

  programs.command-not-found.enable = true;
  programs.home-manager.enable = true;

  services.picom.enable = true;
  services.picom.shadow = true;
  services.picom.settings = {
    clip-shadow-above = "g:a:lxqt-panel";
  };

  manual.html.enable = true;

  # Nicely reload system units when changing configs
  systemd.user.startServices = "sd-switch";
}

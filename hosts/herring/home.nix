
{ inputs, pkgs, ... }:
{
  imports = [
    ../../modules/agda.nix
    ../../modules/ty.nix
    ../../modules/ruff.nix
    ../../modules/nvim.nix
  ];


  programs.agda = {
    enable = true;
    agdaPackage = pkgs.agda.unwrapped;
    agdaStdlibPackage = pkgs.agdaPackages.standard-library.overrideAttrs (_: {
      version = "master";
      src = inputs.agda-stdlib;
    });
  };
  programs.ty.enable = true;
  programs.ruff.enable = true;

  nixpkgs = {
    # You can add overlays here
    # Configure your nixpkgs instance
    overlays = [
      inputs.cornelis.overlays.cornelis
      inputs.agda.overlays.default
    ];
    config = {
      # Disable if you don't want unfree packages
      allowUnfree = true;
      # Workaround for https://github.com/nix-community/home-manager/issues/2942
      allowUnfreePredicate = (_: true);
    };
  };

  home = { 
    username = "fm";
    homeDirectory = "/home/fm";

    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.05";

    sessionVariables = {
      XDG_TERMINAL = "ghostty";
      TERMINAL = "ghostty";
      EDITOR="nvim";
      BROWSER="firefox";
    };
  
    packages = with pkgs; [
      # Python
      # (python3.withPackages (ps: with ps; [ numpy matplotlib pandas notebook scikit-learn]))

      # Fonts
      # lmodern

      # System and utilities
      lxqt.lxqt-themes
      (kdePackages.oxygen-icons.overrideAttrs (old: {
        postInstall = (old.postInstall or "") + ''
          rm -f \
            "$out/share/icons/oxygen/simbolicActions/22x22/actions/go-first copy.svg" \
            "$out/share/icons/oxygen/simbolicActions/24x24/actions/go-first copy.svg" \
            "$out/share/icons/oxygen/simbolicActions/48x48/actions/go-first copy.svg"
        '';
      }))
      powertop
      ncdu
      pciutils
      # yt-dlp
      ffmpeg
      pandoc
      magic-wormhole
      htop
      gnumake
      graphviz
      inotify-tools
      unzip

      # Applications
      # fastfetch
      kitty
      qpwgraph
      firefox
      keepassxc
      kdePackages.kolourpaint
      kdePackages.okular
      thunderbird
      mpv
      qbittorrent

      # LLVM
      # (llvmPackages_15.libllvm.override{debugVersion = true;})
      # llvmPackages_15.clangUseLLVM
      # lldb_15
      
      # Haskell and Agda
      haskell.compiler.ghc914
      # haskell.compiler.ghc967
      # hlint
      haskellPackages.cabal-install
      haskell.packages.ghc914.haskell-language-server
      # haskellPackages.stylish-haskell
      haskellPackages.hoogle
      zlib


      # erlang
      # erlang-language-platform
        
      haskellPackages.BNFC
      haskellPackages.alex
      haskellPackages.happy
      python3

      # Other
      ltex-ls-plus
      texliveSmall

      yt-dlp
      llvmPackages_18.libllvm
      (lib.hiPrio clang)
      eduvpn-client
      gcr_3 # gnome-keyring prompter
      nasm
      codex
      spirv-tools
      spotify

      cmake
      # Keep Clang as the default for shared commands such as cpp.
      (lib.lowPrio gcc)
      pkg-config
      SDL2
      glew
      glm
      libGL
      libGLU
    ];
  };


  xdg.mimeApps = {
    enable = true;
    defaultApplications = {
      "application/pdf" = [ "okular.desktop" ];
      "text/html" = [ "firefox.desktop" ];
      "x-scheme-handler/http" = [ "firefox.desktop" ];
      "x-scheme-handler/https" = [ "firefox.desktop" ];
      "x-scheme-handler/about" = [ "firefox.desktop" ];
      "x-scheme-handler/unknown" = [ "firefox.desktop" ];
    };
  };

  programs.jujutsu = {
    enable = true;
    settings = {
      user = {
        name = "fredins";
        email = "fredin.martin@gmail.com";
      };
      ui.default-command = "log";
      ui.diff-formatter = ":git";
    };
  };


  programs.ghostty = {
    enable = true;
    settings = {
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
  programs.git = {
    enable = true;
    settings = {
      user.name = "fredins";
      user.email = "fredin.martin@gmail.com";
      init.defaultBranch = "master";
      # pull.rebase = true;
    };
  };

  programs.bash = {
    enable = true;
    initExtra = ''export PS1="┌──[\w] \[\e[1m\]\$(git branch --show-current 2> /dev/null)\[\e[0m\]\n└─\[\e[1m\]λ\[\e[0m\] "'';
    historyControl = ["erasedups"];
    bashrcExtra = ''
      export EDITOR="nvim";
      export BROWSER="firefox"
      export PATH=$PATH:/home/fm/.local/bin:/home/fm/.cabal/bin
    '';
  };


  # services.gnome-keyring.enable = true;

  services.kdeconnect = {
    enable = true;
    indicator = false;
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

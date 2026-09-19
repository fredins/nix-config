{ pkgs, ... }:
{
  imports = [
    ../../modules/agda.nix
    ../../modules/ty.nix
    ../../modules/ruff.nix
    ../../modules/nvim.nix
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

  nix = {
    package = pkgs.nix;
    settings.experimental-features = [ "nix-command" "flakes" ];
  };

  home = { 
    username = "marfre03";
    homeDirectory = "/home/marfre03";
    # https://nixos.wiki/wiki/FAQ/When_do_I_update_stateVersion
    stateVersion = "22.05";
    packages = with pkgs; [ 
      ghc 
      haskellPackages.hoogle
      ncdu
      mosh
    ];
  };

  programs.command-not-found.enable = true;
  programs.home-manager.enable = true;

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
  };

  programs.jujutsu = {
    enable = true;
    settings = {
      user = {
        name = "Martin Fredin";
        email = "martin.fredin@arm.com";
      };
      ui.default-command = "log";
    };
  };

  programs.git = {
    enable = true;
    settings.init.defaultBranch = "master";
  };


  manual.html.enable = true;

  # Nicely reload system units when changing configs
  systemd.user.startServices = "sd-switch";
}

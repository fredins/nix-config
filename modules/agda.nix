{ config, lib, pkgs, ... }:
let
  cfg = config.programs.agda;

  agdaWithStdlib =
    if cfg.agdaStdlibPackage == null then
      cfg.agdaPackage
    else
      let
        libraryFile = pkgs.agdaPackages.mkLibraryFile [ cfg.agdaStdlibPackage ];
      in
      pkgs.runCommand "agda-with-selected-library" {
        nativeBuildInputs = [ pkgs.makeWrapper ];
      } ''
        mkdir -p "$out/bin"
        makeWrapper ${lib.getExe' cfg.agdaPackage "agda"} "$out/bin/agda" --add-flags "--library-file=${libraryFile}"
        if [ -e ${lib.getExe' cfg.agdaPackage "agda-mode"} ]; then
          ln -s ${lib.getExe' cfg.agdaPackage "agda-mode"} "$out/bin/agda-mode"
        fi
      '';
in
{
  options.programs.agda = {
    enable = lib.mkEnableOption "Agda and its Cornelis Neovim integration";

    agdaPackage = lib.mkOption {
      type = lib.types.package;
      default = pkgs.agda.unwrapped;
      description = "Unwrapped Agda executable used in the user environment and by Cornelis.";
    };

    agdaStdlibPackage = lib.mkOption {
      type = lib.types.nullOr lib.types.package;
      default = pkgs.agdaPackages.standard-library;
      description = ''
        Agda standard library to register with Agda. Set to null for no
        managed library, or provide a compatible Agda library package with
        a libraryFile attribute.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.agdaStdlibPackage == null || cfg.agdaStdlibPackage ? libraryFile;
        message = "programs.agda.agdaStdlibPackage must have a libraryFile attribute.";
      }
    ];

    home.packages = [ agdaWithStdlib ];
    programs.neovim = lib.mkIf config.programs.neovim.enable {
      extraPackages = [ agdaWithStdlib pkgs.cornelis ];
      plugins = [ (import ./nvim/cornelis.nix { inherit pkgs; }) ];
    };
  };
}

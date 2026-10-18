{ inputs, pkgs, ... }:
let
  xmonadConfig = inputs.xmonad-config.packages.${pkgs.stdenv.hostPlatform.system}.default;
in {
  xsession.windowManager.command = "${xmonadConfig}/bin/xmonad-config";
  home.packages = [ xmonadConfig ];
}

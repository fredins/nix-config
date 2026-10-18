{ inputs, pkgs, ... }:

let
  xmonadConfig = inputs.xmonad-config.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./float-graphics-labs.patch ];
  });
in
{
  environment.systemPackages = [ xmonadConfig ];

  services.xserver.windowManager.session = [
    {
      name = "xmonad-config";
      start = ''
        ${xmonadConfig}/bin/xmonad-config &
        waitPID=$!
      '';
    }
  ];
}

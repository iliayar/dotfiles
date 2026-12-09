{ config, lib, pkgs, rex-rune, ... }:

{
  imports = [ ./rex-ghostty.nix ];

  options.custom.misc.rex.enable = lib.mkEnableOption "the personal Rex terminal server";

  config = lib.mkIf config.custom.misc.rex.enable {
    programs.rex.enable = true;
    services.rex.enable = true;

    home.packages = [ rex-rune.packages.${pkgs.stdenv.hostPlatform.system}.default ];
  };
}

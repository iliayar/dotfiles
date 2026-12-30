{ config, lib, pkgs, rex-rune, agent-tools, ... }:

{
  imports = [ ./rex-ghostty.nix ];

  options.custom.misc.rex.enable = lib.mkEnableOption "the personal Rex terminal server";

  config = lib.mkIf config.custom.misc.rex.enable {
    programs.rex = {
      enable = true;
      config = ''
        dofile("${agent-tools}/rex/init.lua")
        ${builtins.readFile ./rex/init.lua}
      '';
    };
    services.rex.enable = pkgs.stdenv.hostPlatform.isLinux;

    home.packages = lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      rex-rune.packages.${pkgs.stdenv.hostPlatform.system}.default
    ];
  };
}

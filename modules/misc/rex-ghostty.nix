{ config, lib, pkgs, ... }:

let
  ghostty = config.programs.ghostty.settings;
  themeSetting = lib.last ghostty.theme;
  theme = appearance:
    let
      prefix = "${appearance}:";
      name = lib.findFirst (lib.hasPrefix prefix) themeSetting (lib.splitString "," themeSetting);
    in
    "ghostty:${lib.removePrefix prefix name}";

  workspaceDefaults = pkgs.writeText "rex-rune-ghostty.json" (builtins.toJSON {
    chrome_theme = theme "dark";
    dark_chrome_theme = theme "dark";
    light_chrome_theme = theme "light";
    match_system_appearance = false;
    appearance_slots_seeded = true;
    terminal_theme = "follow_chrome";
    terminal_theme_chosen = true;
    font_family = builtins.head ghostty.font-family;
    font_size = lib.last ghostty.font-size;
    font_size_unit = "pt";
    terminal.cursor_style = lib.last ghostty.cursor-style;
  });

  # Keep the workspace writable: Rex Rune saves hosts, sessions and UI state here.
  importWorkspace = pkgs.writeShellApplication {
    name = "import-rex-rune-ghostty";
    runtimeInputs = [ pkgs.coreutils pkgs.jq ];
    text = ''
      workspace=$1
      input=$workspace
      if [[ ! -e $input ]]; then
        input=${workspaceDefaults}
      fi
      umask 077
      mkdir -p -- "$(dirname -- "$workspace")"
      tmp=$(mktemp -- "$workspace.XXXXXX")
      trap 'rm -f -- "$tmp"' EXIT
      jq -es --slurpfile settings ${workspaceDefaults} '
        if length == 1 and (.[0] | type) == "object" then
          .[0] * $settings[0]
        else error("expected a Rex Rune workspace object") end
      ' "$input" > "$tmp"
      if ! cmp -s -- "$workspace" "$tmp"; then
        mv -fT -- "$tmp" "$workspace"
      fi
    '';
  };

  directionArgs = action: direction: { inherit action; args = { inherit direction; }; };
  directions = [ "left" "right" "up" "down" ];
  actions = {
    new_tab.action = "client.tab.new";
    close_surface.action = "client.close";
    next_tab.action = "client.tab.next";
    previous_tab.action = "client.tab.previous";
    "move_tab:1" = directionArgs "client.tab.move" "right";
    "move_tab:-1" = directionArgs "client.tab.move" "left";
    toggle_split_zoom.action = "pane.zoom";
    start_search.action = "client.search";
    paste_from_clipboard.action = "pane.paste";
    copy_to_clipboard.action = "pane.copy";
    "increase_font_size:2".action = "client.font.increase";
    "decrease_font_size:2".action = "client.font.decrease";
    reset_font_size.action = "client.font.reset";
  }
  // lib.listToAttrs (map (direction: lib.nameValuePair "new_split:${direction}" (directionArgs "pane.split" direction)) directions)
  // lib.listToAttrs (map (direction: lib.nameValuePair "goto_split:${direction}" (directionArgs "pane.focus" direction)) directions)
  // lib.listToAttrs (map (index: lib.nameValuePair "goto_tab:${toString index}" {
    action = "client.tab.goto";
    args = { inherit index; };
  }) (lib.range 1 10));

  bindings = lib.concatMap (binding:
    let parts = lib.splitString "=" binding;
    in lib.optional (builtins.length parts == 2) {
      key = builtins.head parts;
      command = lib.last parts;
    }
  ) ghostty.keybind;

  shortcuts = lib.concatMap ({ key, command }:
    lib.optional (builtins.hasAttr command actions) ({
      keys = lib.replaceStrings [ "+plus" "+minus" "+slash" ] [ "+=" "+-" "+[Slash]" ] key;
    } // actions.${command})
  ) bindings;

  resizeBindings = lib.concatMapStringsSep "\n" ({ key, command }:
    let
      luaKey = builtins.toJSON key;
      # Rex resizes in percentage points, not Ghostty's pixels.
      resize = builtins.match "resize_split:(left|right|up|down),[0-9]+" command;
    in
    if command == "activate_key_table:resize" then
      ''rex.bind(${luaKey}, "client.mode.enter", { name = "resize" })''
    else if command == "deactivate_key_table" && lib.hasPrefix "resize/" key then
      ''rex.bind(${luaKey}, "client.mode.exit")''
    else if resize != null && lib.hasPrefix "resize/" key then
      ''rex.bind(${luaKey}, "pane.resize", { direction = ${builtins.toJSON (builtins.head resize)} })''
    else
      ""
  ) bindings;
in
{
  config = lib.mkIf (config.custom.misc.rex.enable && config.programs.ghostty.enable) {
    programs.rex.config = ''
      rex.mode("resize", { exclusive = true })
      ${resizeBindings}
    '';

    xdg.configFile."rex-rune/shortcuts.json".text = builtins.toJSON { inherit shortcuts; };

    home.activation.importRexRuneGhostty = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
      run ${lib.getExe importWorkspace} ${lib.escapeShellArg "${config.xdg.configHome}/rex-rune/workspace.json"}
    '';
  };
}

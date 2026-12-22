{ lib ? import <nixpkgs/lib>, collective-lib ? import ./. { inherit lib; }, ... }:

with collective-lib;
with collective-lib.clib;

# Utilities for configuring window management intents and bindings independently from the WM.
# Maps desktop manipulation in a way that can be shared across sway/i3/hyprland/etc
let
  types = lib.types;
  mkOption = lib.mkOption;
  darwinOpenTerminal = lib.concatStringsSep " " [
    ''display="$(yabai -m query --displays --display 2>/dev/null | jq -r '.index // empty')";''
    ''rule_label="ghostty-alt-shift-enter-$$";''
    ''rule_added=0;''
    ''if [ -n "$display" ] && yabai -m rule --add --one-shot label="$rule_label" app="^Ghostty$" display="^$display"; then rule_added=1; fi;''
    ''if ! osascript''
    ''-e 'tell application "Ghostty"' ''
    ''-e 'set cfg to new surface configuration' ''
    ''-e 'if (count of windows) > 0 then' ''
    ''-e 'try' ''
    ''-e 'set sourceTerminal to focused terminal of selected tab of front window' ''
    ''-e 'set sourceDirectory to working directory of sourceTerminal' ''
    ''-e 'if sourceDirectory is not missing value and sourceDirectory is not "" then set initial working directory of cfg to sourceDirectory' ''
    ''-e 'end try' ''
    ''-e 'end if' ''
    ''-e 'new window with configuration cfg' ''
    ''-e 'end tell' ''
    ''>/dev/null 2>&1; then''
    ''if [ "$rule_added" -eq 1 ]; then yabai -m rule --remove "$rule_label" >/dev/null 2>&1 || true; fi;''
    ''exit 1;''
    ''fi''
  ];
in rec {
  typeWMOption = boundCommand types.anything;
  typeWMOptions = types.listOf typeWMOption;
  typeWMGesture = types.submodule {
    options = {
      gesture = mkOption { type = binding.gesture; };
      cmd = mkOption { type = commandWithArgs types.attrs; };
    };
  };
  commandWithArgs = argType: types.submodule {
    options = {
      tag = mkOption {
        description = "The type of command";
        type = types.enum [
          "goToWorkspace"
          "currentToWorkspace"
          "killCurrent"
          "fullscreen"
          "exitSession"
          "focusUp"
          "focusDown"
          "focusLeft"
          "focusRight"
          "moveWindowUp"
          "moveWindowDown"
          "moveWindowLeft"
          "moveWindowRight"
          "openTerminal"
          "openLauncher"
          "exec"
          "reloadConfig"
          "floatCurrent"
          "pseudofloatCurrent"
          "pinCurrent"
          "growUp"
          "growDown"
          "growLeft"
          "growRight"
          "balanceWindows"
          "screenshot"
          "volumeUp"
          "volumeDown"
          "volumeMute"
          "brightnessUp"
          "brightnessDown"
          "toggleOutput"
          "toggleSplit"
          "nextWorkspace"
          "previousWorkspace"
          "stepWorkspace"
          "cycleWorkspaceOnOutput"
          "rotateCW"
          "flip"
        ];
      };
      args = mkOption {
        type = argType;
        default = {};
        description = "The arguments for the command";
      };
    };
  };
  boundCommand = argType: types.submodule {
    options = {
      bind = mkOption {
        type = types.nullOr binding.bind;
        description = "The binding for the command";
      };
      cmd = mkOption {
        type = commandWithArgs argType;
        description = "The command to bind";
      };
    };
  };
  mkB = b: c: { bind = b; cmd = c; };
  mkG = gesture: cmd: { inherit gesture cmd; };
  mkB1 = b: c: { bind = (binding.oneKey b); cmd = c; };
  mkBMod = b: c: { bind = (binding.modAnd b); cmd = c; };
  mkBCtrl = b: c: { bind = (binding.ctrlAnd b); cmd = c; };
  mkBSuper = b: c: { bind = (binding.superAnd b); cmd = c; };
  mkBSuperShift = b: c: { bind = (binding.superShiftAnd b); cmd = c; };
  mkBModShift = b: c: { bind = (binding.modShiftAnd b); cmd = c; };
  mkBModCtrlShift = b: c: { bind = (binding.modCtrlShiftAnd b); cmd = c; };
  mkKeybindCmd = wm: bind: cmd: {
    sway = {
      keybindings = {
        "${binding.mkBind.sway bind}" = cmd;
      };
    };
    i3 = {
      keybindings = {
        "${binding.mkBind.i3 bind}" = cmd;
      };
    };
    hyprland = {
      bind = [
        "${binding.mkBind.hypr bind}, ${cmd}"
      ];
    };
    skhd = "${binding.mkBind.skhd bind} : ${cmd}";
  }.${wm};
  actions = {
    goToWorkspace = workspaceIndex: {
      tag = "goToWorkspace";
      args = { n = workspaceIndex; };
    };
    exec = execCmd: {
      tag = "exec";
      args = { execCmd = execCmd; };
    };
    toggleOutput = disp: {
      tag = "toggleOutput";
      args = { disp = disp; };
    };
    currentToWorkspace = workspaceIndex: {
      tag = "currentToWorkspace";
      args = { n = workspaceIndex; };
    };
    killCurrent = { tag = "killCurrent"; };
    fullscreen = { tag = "fullscreen"; };
    exitSession = { tag = "exitSession"; };
    focusUp = { tag = "focusUp"; };
    focusDown = { tag = "focusDown"; };
    focusLeft = { tag = "focusLeft"; };
    focusRight = { tag = "focusRight"; };
    moveWindowUp = { tag = "moveWindowUp"; };
    moveWindowDown = { tag = "moveWindowDown"; };
    moveWindowLeft = { tag = "moveWindowLeft"; };
    moveWindowRight = { tag = "moveWindowRight"; };
    openTerminal = { tag = "openTerminal"; };
    openLauncher = { tag = "openLauncher"; };
    reloadConfig = { tag = "reloadConfig"; };
    floatCurrent = { tag = "floatCurrent"; };
    pseudofloatCurrent = { tag = "pseudofloatCurrent"; };
    pinCurrent = { tag = "pinCurrent"; };
    toggleSplit = { tag = "toggleSplit"; };
    growLeft = { tag = "growLeft"; };
    growRight = { tag = "growRight"; };
    growUp = { tag = "growUp"; };
    growDown = { tag = "growDown"; };
    balanceWindows = { tag = "balanceWindows"; };
    screenshot = { tag = "screenshot"; };
    volumeUp = { tag = "volumeUp"; };
    volumeDown = { tag = "volumeDown"; };
    volumeMute = { tag = "volumeMute"; };
    brightnessUp = { tag = "brightnessUp"; };
    brightnessDown = { tag = "brightnessDown"; };
    nextWorkspace = { tag = "nextWorkspace"; };
    previousWorkspace = { tag = "previousWorkspace"; };
    # Numeric adjacency, including empty workspaces; unlike next/previous in i3/Sway.
    stepWorkspace = delta:
      assert lib.elem delta [ (-1) 1 ];
      {
        tag = "stepWorkspace";
        args = { inherit delta; };
      };
    # Existing workspaces on the focused output only, wrapping at either end.
    # Native selectors keep output resolution and switching in one WM command.
    cycleWorkspaceOnOutput = delta:
      assert lib.elem delta [ (-1) 1 ];
      {
        tag = "cycleWorkspaceOnOutput";
        args = { inherit delta; };
      };
    rotateCW = { tag = "rotateCW"; };
    flip = { tag = "flip"; };
  };
  # Keep action rendering separate from the trigger (key, gesture, or IPC).
  implWith = runs: wm: cmd:
    (let
      args = cmd.args or {};
    in rec {
      i3 = sway // {
        stepWorkspace = runs "exec --no-startup-id collective-workspace-step i3 ${toString args.delta}";
        goToWorkspace = runs "workspace number ${toString args.n}";
        exec = runs ''exec "${toString args.execCmd}"'';
        toggleOutput = runs ''output "${args.disp.defaultOutput}" toggle'';
        currentToWorkspace = runs ''move container to workspace ${toString args.n}'';
        killCurrent = runs "kill";
        fullscreen = runs "fullscreen toggle";
        exitSession = runs ''exec "i3-nagbar -t warning -m 'You pressed the exit shortcut. Do you really want to exit i3? This will end your X session.' -b 'Yes, exit i3' 'i3-msg exit; xfce4-session-logout'"'';
        focusUp = runs "focus up";
        focusDown = runs "focus down";
        focusLeft = runs "focus left";
        focusRight = runs "focus right";
        moveWindowUp = runs "move up";
        moveWindowDown = runs "move down";
        moveWindowLeft = runs "move left";
        moveWindowRight = runs "move right";
        openTerminal = runs ''exec "ghostty || kitty || xterm"'';
        openLauncher = runs ''exec "rofi -show combi"'';
        reloadConfig = runs "reload";
        floatCurrent = runs "floating toggle";
        pseudofloatCurrent = runs "floating toggle";
        pinCurrent = runs "sticky toggle";
        toggleSplit = runs "layout toggle split";
        growLeft = runs "resize shrink width 5 px or 5 ppt";
        growRight = runs "resize grow width 5 px or 5 ppt";
        growUp = runs "resize grow height 5 px or 5 ppt";
        growDown = runs "resize shrink height 5 px or 5 ppt";
        balanceWindows = runs ''exec "echo unimplemented"'';
        screenshot = runs ''exec "xfce4-screenshooter -c -r"'';
        volumeUp = runs ''exec "pactl set-sink-volume @DEFAULT_SINK@ +5%"'';
        volumeDown = runs ''exec "pactl set-sink-volume @DEFAULT_SINK@ -5%"'';
        volumeMute = runs ''exec "pactl set-sink-mute @DEFAULT_SINK@ toggle"'';
        brightnessUp = runs ''exec "light -A 10"'';
        brightnessDown = runs ''exec "light -U 10"'';
        nextWorkspace = runs "workspace next";
        previousWorkspace = runs "workspace previous";
        rotateCW = runs ''exec "echo unimplemented"'';
        flip = runs ''exec "echo unimplemented"'';
      };
      sway = {
        # i3 inherits this command too. Never use global next/prev here.
        cycleWorkspaceOnOutput = runs "workspace ${if args.delta == 1 then "next" else "prev"}_on_output";
        stepWorkspace = runs "exec collective-workspace-step sway ${toString args.delta}";
        goToWorkspace = runs "workspace number ${toString args.n}";
        exec = runs ''exec "${toString args.execCmd}"'';
        toggleOutput = runs ''output "${args.disp.defaultOutput}" toggle'';
        currentToWorkspace = runs ''move container to workspace number ${toString args.n}'';
        killCurrent = runs "kill";
        fullscreen = runs "fullscreen toggle";
        exitSession = runs ''exec swaynag -t warning -m 'You pressed the exit shortcut. Do you really want to exit sway? This will end your Wayland session.' -b 'Yes, exit sway' 'swaymsg exit' '';
        focusUp = runs "focus up";
        focusDown = runs "focus down";
        focusLeft = runs "focus left";
        focusRight = runs "focus right";
        moveWindowUp = runs "move up";
        moveWindowDown = runs "move down";
        moveWindowLeft = runs "move left";
        moveWindowRight = runs "move right";
        openTerminal = runs ''exec "ghostty || kitty || xterm"'';
        openLauncher = runs ''exec "rofi -show combi"'';
        reloadConfig = runs "reload";
        floatCurrent = runs "floating toggle";
        pseudofloatCurrent = runs "floating toggle";
        pinCurrent = runs "sticky toggle";
        toggleSplit = runs "layout toggle split";
        growLeft = runs "resize shrink width 5 px or 5 ppt";
        growRight = runs "resize grow height 5 px or 5 ppt";
        growUp = runs "resize grow width 5 px or 5 ppt";
        growDown = runs "resize shrink height 5 px or 5 ppt";
        balanceWindows = runs ''exec "echo unimplemented"'';
        screenshot = runs ''exec "grim -g \"$(slurp)\" ~/Pictures/$(date +\"screenshot-%Y-%m-%d-%H%M%S\").png"'';
        volumeUp = runs ''exec "pactl set-sink-volume @DEFAULT_SINK@ +5%"'';
        volumeDown = runs ''exec "pactl set-sink-volume @DEFAULT_SINK@ -5%"'';
        volumeMute = runs ''exec "pactl set-sink-mute @DEFAULT_SINK@ toggle"'';
        brightnessUp = runs ''exec "light -A 10"'';
        brightnessDown = runs ''exec "light -U 10"'';
        nextWorkspace = runs "workspace next";
        previousWorkspace = runs "workspace previous";
        rotateCW = runs ''exec "echo unimplemented"'';
        flip = runs ''exec "echo unimplemented"'';
      };
      hyprland = {
        # m cycles existing workspaces on this monitor; e crosses monitors and
        # plain +/- creates numeric neighbours, potentially on another output.
        cycleWorkspaceOnOutput = runs "workspace, m${if args.delta == 1 then "+1" else "-1"}";
        stepWorkspace = runs "exec, collective-workspace-step hyprland ${toString args.delta}";
        goToWorkspace = runs "workspace, ${toString args.n}";
        exec = runs "exec, ${toString args.execCmd}";
        toggleOutput =
          let
            disp = args.disp;
            field = if disp.name != "" then "description" else "name";
            target = lib.escapeShellArg (if disp.name != "" then disp.name else disp.defaultOutput);
            enable = lib.escapeShellArg (display.toHypr (disp // { enable = true; }));
            disable = lib.escapeShellArg (display.toHypr (disp // { enable = false; }));
          # Include disabled outputs, inspect only the requested panel, and
          # compare a boolean value rather than testing a nonempty "0"/"1".
          # Query errors/missing outputs must not issue a monitor command.
          in runs (lib.concatStringsSep " " [
            ''exec, monitors=$(hyprctl -j monitors all) &&''
            ''disabled=$(printf '%s' "$monitors" | jq -er --arg target ${target} '[.[] | select(.${field} == $target)] | if length == 1 and (.[0].disabled | type) == "boolean" then .[0].disabled | tostring else error("Cannot determine output state") end') &&''
            ''if [ "$disabled" = true ]; then hyprctl keyword monitor ${enable};''
            ''else hyprctl keyword monitor ${disable}; fi''
          ]);
        currentToWorkspace = runs ''movetoworkspacesilent, ${toString args.n}'';
        killCurrent = runs "killactive";
        fullscreen = runs "fullscreen, 0";
        exitSession = runs ''exit'';
        focusUp = runs "movefocus, u";
        focusDown = runs "movefocus, d";
        focusLeft = runs "movefocus, l";
        focusRight = runs "movefocus, r";
        moveWindowUp = runs "movewindow, u";
        moveWindowDown = runs "movewindow, d";
        moveWindowLeft = runs "movewindow, l";
        moveWindowRight = runs "movewindow, r";
        openTerminal = runs ''exec, ghostty || kitty || xterm'';
        openLauncher = runs ''exec, rofi -show combi'';
        reloadConfig = runs "exec, hyprctl reload";
        floatCurrent = runs "togglefloating";
        pseudofloatCurrent = runs "pseudo";
        pinCurrent = runs "pin";
        toggleSplit = runs "layoutmsg, togglesplit";
        growLeft = runs "resizeactive, -100 0";
        growRight = runs "resizeactive, 100 0";
        growUp = runs "resizeactive, 0 -100";
        growDown = runs "resizeactive, 0 100";
        balanceWindows = runs "exec, echo unimplemented";
        screenshot = runs ''exec, grim -g "$(slurp)" ~/Pictures/$(date +'screenshot-%Y-%m-%d-%H%M%S').png'';
        volumeUp = runs "exec, pactl set-sink-volume @DEFAULT_SINK@ +5%";
        volumeDown = runs "exec, pactl set-sink-volume @DEFAULT_SINK@ -5%";
        volumeMute = runs "exec, pactl set-sink-mute @DEFAULT_SINK@ toggle";
        brightnessUp = runs "exec, light -A 10";
        brightnessDown = runs "exec, light -U 10";
        nextWorkspace = runs "workspace, +1";
        previousWorkspace = runs "workspace, -1";
        rotateCW = runs ''exec, hypr --rotate'';
        flip = runs ''exec, hypr --flip'';
      };
      skhd = 
        let
          resizeBy = 50;
        in {
          goToWorkspace = runs "yabai -m space --focus ${toString args.n}";
          exec = runs ''${toString args.execCmd}'';
          toggleOutput = runs ''echo unimplemented'';
          currentToWorkspace = runs ''yabai -m window --space ${toString args.n}'';
          killCurrent = runs "yabai -m window --close";
          fullscreen = runs "yabai -m window --toggle zoom-fullscreen";
          exitSession = runs ''echo unimplemented'';
          focusUp = runs "yabai -m window --focus north";
          focusDown = runs "yabai -m window --focus south";
          focusLeft = runs "yabai -m window --focus west";
          focusRight = runs "yabai -m window --focus east";
          moveWindowUp = runs "yabai -m window --swap north";
          moveWindowDown = runs "yabai -m window --swap south";
          moveWindowLeft = runs "yabai -m window --swap west";
          moveWindowRight = runs "yabai -m window --swap east";
          openTerminal = runs darwinOpenTerminal;
          openLauncher = runs ''echo unimplemented'';
          reloadConfig = runs "yabai --restart-service; skhd --reload";
          floatCurrent = runs "yabai -m window --toggle float; yabai -m window --grid 4:4:1:1:2:2togglefloating";
          pseudofloatCurrent = runs "echo unimplemented";
          pinCurrent = runs "yabai -m window --toggle sticky";
          toggleSplit = runs "yabai -m window --toggle split";
          growLeft = runs "yabai -m window --resize left:-${toString resizeBy}:0 || yabai -m window --resize right:-${toString resizeBy}:0";
          growRight = runs "yabai -m window --resize right:${toString resizeBy}:0 || yabai -m window --resize left:${toString resizeBy}:0";
          growUp = runs "yabai -m window --resize top:0:-${toString resizeBy} || yabai -m window --resize bottom:0:-${toString resizeBy}";
          growDown = runs "yabai -m window --resize bottom:0:${toString resizeBy} || yabai -m window --resize top:0:${toString resizeBy}";
          balanceWindows = runs "yabai -m space --equalize";
          screenshot = runs ''screencapture -s ~/Pictures/screenshot-"$(date '+%F %H.%M.%S')".png'';
          volumeUp = runs ''VOL=$(m volume | rg -o '\d+' 2>&1 | xargs echo -n) m volume --set $(( VOL + 5 ))'';
          volumeDown = runs ''VOL=$(m volume | rg -o '\d+' 2>&1 | xargs echo -n) m volume --set $(( VOL - 5 ))'';
          volumeMute = runs ''m volume $((m volume 2>&1 | rg Unmuted >/dev/null && echo "--mute") || echo "--unmute")'';
          brightnessUp = runs "m display --up";
          brightnessDown = runs "m display --down";
          nextWorkspace = runs ''skhd -k "ctrl + right"'';
          previousWorkspace = runs ''skhd -k "ctrl + left"'';
          rotateCW = runs ''echo unimplemented'';
          flip = runs ''echo unimplemented'';
        };
    }.${wm}.${cmd.tag});
  impl = wm: bc: implWith (mkKeybindCmd wm bc.bind) wm bc.cmd;
  toCommand = implWith (command: command);
  toGesture = wm: bg: {
    hyprland = "${binding.mkGesture.hypr bg.gesture}, dispatcher, ${toCommand "hyprland" bg.cmd}";
    sway = "bindgesture ${binding.mkGesture.sway bg.gesture} ${toCommand "sway" bg.cmd}";
    # libinput-gestures parses argv with shlex; quote the whole i3 IPC command.
    i3 = "${binding.mkGesture.libinput bg.gesture} i3-msg ${lib.escapeShellArg (toCommand "i3" bg.cmd)}";
  }.${wm};
  workspaceStepScript = builtins.readFile ./wm-workspace-step.sh;
  openSuplexScript = builtins.readFile ./wm-open-suplex.sh;
  toConfig = impl;
  toi3Config = toConfig "i3";
  toSwayConfig = toConfig "sway";
  toHyprlandSetting = toConfig "hyprland";
  toConfigs = wm: map (toConfig wm);
  toi3Configs = toConfigs "i3";
  toSwayConfigs = toConfigs "sway";
  toHyprlandSettings = toConfigs "hyprland";
  toSkhdConfig = toConfig "skhd";
  toSkhdSettings = toConfigs "skhd";
}

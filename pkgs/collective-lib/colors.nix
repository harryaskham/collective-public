{ lib ? import <nixpkgs/lib>, collective-lib ? import ./. { inherit lib; }, ... }:

with lib;
with collective-lib.typed;

rec {
  # All colors in "#RRGGBB" format
  schemeType = types.submodule {
    options = {
      ordering = mkOption { 
        type = types.enum [ "ansi" "nord" ];
        description = "The ordering of the colors in the scheme (ansi is in standard 0-15 order, nord has all darks then all lights then colors)";
      };
      foreground = mkOption { type = types.nullOr types.str; default = null; };
      background = mkOption { type = types.nullOr types.str; default = null; };
      selection_foreground = mkOption { type = types.nullOr types.str; default = null; };
      selection_background = mkOption { type = types.nullOr types.str; default = null; };
      url_color = mkOption { type = types.nullOr types.str; default = null; };
      cursor = mkOption { type = types.nullOr types.str; default = null; };
      color0 = mkOption { type = types.str; };
      color1 = mkOption { type = types.str; };
      color2 = mkOption { type = types.str; };
      color3 = mkOption { type = types.str; };
      color4 = mkOption { type = types.str; };
      color5 = mkOption { type = types.str; };
      color6 = mkOption { type = types.str; };
      color7 = mkOption { type = types.str; };
      color8 = mkOption { type = types.str; };
      color9 = mkOption { type = types.str; };
      color10 = mkOption { type = types.str; };
      color11 = mkOption { type = types.str; };
      color12 = mkOption { type = types.str; };
      color13 = mkOption { type = types.str; };
      color14 = mkOption { type = types.str; };
      color15 = mkOption { type = types.str; };
    };
  };
  mkSchemeOption = mkOption { type = schemeType; };

  # Formatting for configs
  rawHex = c:
    if c == null then null
    else if substring 0 1 c == "#" then substring 1 (size c) c
    else c;
  withHash = c:
    if c == null then null
    else if substring 0 1 c == "#" then c 
    else "#${c}";
  with0x = c: "0x${rawHex c}";
  asRGB = c: "rgb(${rawHex c})";

  # Indexing into themes with formatting
  icol = scheme: i: scheme."color${toString i}";
  i0x = scheme: i: with0x (icol scheme i);
  ihex = scheme: i: withHash (icol scheme i);
  irgb = scheme: i: asRGB (icol scheme i);
  igrad = scheme: i: j: angle: "${irgb scheme i} ${irgb scheme j} ${toString angle}deg";

  toAnsiOrderedSchemeLossy = scheme:
    if scheme.ordering == "ansi"
      then scheme
    else if scheme.ordering == "nord"
      then
        scheme
        // (mapSchemeReordered icol [1 11 14 13 9 15 8 5 3 11 14 13 9 15 7 6] scheme)
        // {
          ordering = "ansi";
        }
    else throw "Invalid ordering type: ${scheme.ordering}";

  mapSchemeReordered = colorF: ordering: scheme:
    assert that (length ordering == 16) "Invalid ordering length: ${toString (length ordering)} (${_l_ ordering})";
    mergeAttrsList (imap0 (i: j: { "color${toString i}" = colorF scheme j; }) ordering);

  toOrderedHashedColorList = scheme: (genList (ihex scheme) 16);
  toHashedColorSet = scheme: mergeAttrsList (genList (i: let k = "color${toString i}"; in { ${k} = scheme.${k}; }) 16);

  # Scheme conversion for various systems

  fori3 = forSway;

  forSway = lighten: scheme: strings.concatLines(
    imap0 (i: c: ''set $color${toString i} ${c}'') (toOrderedHashedColorList scheme));

  forHyprland = (lighten: scheme: {
    misc = {
      background_color = irgb scheme (if lighten then 5 else 1);
    };
    decoration = {
      shadow = {
        color = irgb scheme 0;
        color_inactive = irgb scheme 0;
      };
    };
    general = {
      "col.inactive_border" = igrad scheme 3 0 45;
      "col.active_border" = igrad scheme 6 8 45;
      "col.nogroup_border" = igrad scheme 3 0 45;
      "col.nogroup_border_active" = igrad scheme 5 15 45;
    };
    group = {
      "col.border_inactive" = igrad scheme 3 0 45;
      "col.border_active" = igrad scheme 6 8 45;
      "col.border_locked_inactive" = igrad scheme 3 0 45;
      "col.border_locked_active" = igrad scheme 5 15 45;
      groupbar = {
        text_color = irgb scheme 4;
        "col.inactive" = igrad scheme 3 0 45;
        "col.active" = igrad scheme 6 8 45;
        "col.locked_inactive" = igrad scheme 3 0 45;
        "col.locked_active" = igrad scheme 5 15 45;
      };
    };
  });

  # At least for https://github.com/connorholyday/nord-kitty/blob/master/nord.conf
  # some colors are reused and bg/fg are not reused in the scheme
  # I then alter the cursor/url/selections to be from the scheme too
  forKitty = scheme: _b_ ''
    foreground ${withHash scheme.foreground}
    background ${withHash scheme.background}
    selection_foreground ${withHash scheme.selection_foreground}
    selection_background ${withHash scheme.selection_background}
    url_color ${withHash scheme.url_color}
    cursor ${withHash scheme.cursor}
    ${# Include all other colors in expected order, not nord order
      _ls_ (mapAttrsToList (k: v: "${k} ${v}") (toHashedColorSet (toAnsiOrderedSchemeLossy scheme)))}
  '';

  forAlacritty = scheme: 
    let ansiScheme = toAnsiOrderedSchemeLossy scheme;
    in {
      primary = {
        background = with0x scheme.background;
        foreground = with0x scheme.foreground;
        dim_foreground = "0xa5abb6";  # TODO: in theme?
      };
      cursor = {
        text = i0x scheme 0;
        cursor = with0x scheme.cursor;
      };
      vi_mode_cursor = {
        text = i0x scheme 0;
        cursor = with0x scheme.cursor;
      };
      selection = {
        text = with0x scheme.selection_foreground;
        background = with0x scheme.selection_background;
      };
      search = {
        matches = {
          foreground = i0x scheme 0;
          background = i0x scheme 7;
        };
      };
      normal = {
        black = i0x ansiScheme 0;
        red = i0x ansiScheme 1;
        green = i0x ansiScheme 2;
        yellow = i0x ansiScheme 3;
        blue = i0x ansiScheme 4;
        magenta = i0x ansiScheme 5;
        cyan = i0x ansiScheme 6;
        white = i0x ansiScheme 7;
      };
      bright = {
        black = i0x ansiScheme 8;
        red = i0x ansiScheme 9;
        green = i0x ansiScheme 10;
        yellow = i0x ansiScheme 11;
        blue = i0x ansiScheme 12;
        magenta = i0x ansiScheme 13;
        cyan = i0x ansiScheme 14;
        white = i0x ansiScheme 15;
      };
      dim = {  # TODO: Not standard but from nord.yaml
        black = "0x373e4d";
        red = "0x94545d";
        green = "0x809575";
        yellow = "0xb29e75";
        blue = "0x68809a";
        magenta = "0x8c738c";
        cyan = "0x6d96a5";
        white = "0xaeb3bb";
      };
    };

  #services.mako.settings.*
  forMako = scheme: 
    let ansiScheme = toAnsiOrderedSchemeLossy scheme;
    in {
      background-color = withHash ansiScheme.color15;
      text-color = withHash ansiScheme.color0;
      border-color = withHash ansiScheme.color12;
    };

  forNixOnDroid = scheme:
    { inherit (scheme) foreground background cursor; }
    // toHashedColorSet (toAnsiOrderedSchemeLossy scheme);

  # "#RRGGBB" -> { r; g; b; } as 0-255 integers.
  hexChannels = c:
    let h = rawHex c;
    in {
      r = lib.fromHexString (substring 0 2 h);
      g = lib.fromHexString (substring 2 2 h);
      b = lib.fromHexString (substring 4 2 h);
    };

  # Perceived brightness (ITU-R BT.601 weights) above the midpoint.
  isLightColor = c:
    let ch = hexChannels c;
    in 299 * ch.r + 587 * ch.g + 114 * ch.b > 128 * 1000;

  schemeBackground = scheme:
    withHash (if scheme.background or null != null then scheme.background else scheme.color0);
  schemeForeground = scheme:
    withHash (if scheme.foreground or null != null then scheme.foreground else scheme.color7);

  isLightScheme = scheme: isLightColor (schemeBackground scheme);

  # What a dark Nord stands on, by name: its own Polar Night, or the darker
  # Midnight of the wallpapers. Only the background differs.
  grounds = {
    midnight = "#1A1D23";
    nord = "#2E3440";
  };

  # A dark Nord scheme on the named ground. Light Nord, e-ink and every other
  # scheme have a background of their own and keep it.
  onGround = ground: scheme:
    if scheme.ordering == "nord" && !(isLightScheme scheme)
      then scheme // { background = grounds.${ground}; }
      else scheme;

  # Linear blend of two "#RRGGBB" colours: t = 0 gives a, t = 1 gives b.
  # Used to derive layered UI surfaces (canvas -> surface -> elevated) from
  # any scheme's background and greys.
  mixColors = a: b: t:
    let
      ca = hexChannels a;
      cb = hexChannels b;
      blend = x: y: builtins.floor (x * (1.0 - t) + y * t + 0.5);
      byte = n: lib.toUpper (lib.fixedWidthString 2 "0" (lib.toHexString n));
    in "#${byte (blend ca.r cb.r)}${byte (blend ca.g cb.g)}${byte (blend ca.b cb.b)}";

  # CSS rgba() for a "#RRGGBB" colour and an alpha in [0, 1].
  cssRgba = c: a:
    let ch = hexChannels c;
    in "rgba(${toString ch.r}, ${toString ch.g}, ${toString ch.b}, ${toString a})";

  # Semantic Nord-style palette for UI chrome (bars, menus, lock screens,
  # notifications): nord0-3 are surfaces from the background outwards,
  # nord4-6 text, nord7-10 frost accents, nord11-15 aurora (red, orange,
  # yellow, green, purple), plus the scheme's real background/foreground.
  # Nord-ordered schemes map 1:1. ANSI-ordered schemes (e-ink etc.) are
  # approximated, taking surfaces from the light or dark end to match the
  # background so text stays legible.
  toNordPalette = scheme:
    let
      c = i: withHash scheme."color${toString i}";
      background = schemeBackground scheme;
      foreground = schemeForeground scheme;
      light = isLightScheme scheme;
      named = genAttrs (genList (i: "nord${toString i}") 16) (n: null);
    in
      if scheme.ordering == "nord" then
        mapAttrs (n: _: c (lib.toInt (substring 4 2 n))) named
        // { inherit background foreground light; }
      else {
        nord0 = background;
        nord1 = if light then c 15 else c 0;
        nord2 = if light then c 7 else c 8;
        nord3 = c 8;
        nord4 = foreground;
        nord5 = if light then c 0 else c 7;
        nord6 = if light then c 0 else c 15;
        nord7 = c 6;
        nord8 = c 14;
        nord9 = c 4;
        nord10 = c 12;
        nord11 = c 1;
        nord12 = c 9;
        nord13 = c 3;
        nord14 = c 2;
        nord15 = c 5;
        inherit background foreground light;
      };

  schemes = {
    nord = rec {
      ordering = "nord";
      color0 = "#2E3440";
      color1 = "#3B4252";
      color2 = "#434C5E";
      color3 = "#4C566A";
      color4 = "#D8DEE9";
      color5 = "#E5E9F0";
      color6 = "#ECEFF4";
      color7 = "#8FBCBB";
      color8 = "#88C0D0";
      color9 = "#81A1C1";
      color10 = "#5E81AC";
      color11 = "#BF616A";
      color12 = "#D08770";
      color13 = "#EBCB8B";
      color14 = "#A3BE8C";
      color15 = "#B48EAD";
      foreground = color4;
      background = color0;
      url_color = color10;
      selection_foreground = color0;
      selection_background = color6;
      cursor = color4;
    };

    # Matches the flat 3840x2160 wallpaper/blank/4k-nord0-midnight.png.
    # Keep Nord's ANSI colors intact; only darken the terminal background.
    nord-midnight = onGround "midnight" schemes.nord;

    # Just reverses colors 0-6
    nord-light = rec {
      ordering = "nord";
      color0 = "#ECEFF4";
      color1 = "#E5E9F0";
      color2 = "#D8DEE9";
      color3 = "#4C566A";
      color4 = "#434C5E";
      color5 = "#3B4252";
      color6 = "#2E3440";
      color7 = "#8FBCBB";
      color8 = "#88C0D0";
      color9 = "#81A1C1";
      color10 = "#5E81AC";
      color11 = "#BF616A";
      color12 = "#D08770";
      color13 = "#EBCB8B";
      color14 = "#A3BE8C";
      color15 = "#B48EAD";
      foreground = color4;
      background = color0;
      url_color = color10;
      selection_foreground = color0;
      selection_background = color6;
      cursor = color4;
    };

    # Just reverses fg/bg
    nord-eink = rec {
      ordering = "nord";
      color0 = "#2E3440";
      color1 = "#3B4252";
      color2 = "#434C5E";
      color3 = "#4C566A";
      color4 = "#D8DEE9";
      color5 = "#E5E9F0";
      color6 = "#ECEFF4";
      color7 = "#8FBCBB";
      color8 = "#88C0D0";
      color9 = "#81A1C1";
      color10 = "#5E81AC";
      color11 = "#BF616A";
      color12 = "#D08770";
      color13 = "#EBCB8B";
      color14 = "#A3BE8C";
      color15 = "#B48EAD";
      foreground = color4;
      background = "#ffffff";
      url_color = color10;
      selection_foreground = color4;
      selection_background = color3;
      cursor = color4;
    };

    # from https://github.com/e-ink-colorscheme/e-ink.kitty/blob/main/E-Ink.conf
    imitate-eink-light = rec {
      ordering = "ansi";
      color0 = "#CCCCCC";
      color1 = "#333333";
      color2 = "#9A9A9A";
      color3 = "#868686";
      color4 = "#727272";
      color5 = "#AEAEAE";
      color6 = "#4A4A4A";
      color7 = "#5E5E5E";
      color8 = "#5E5E5E";
      color9 = "#333333";
      color10 = "#9A9A9A";
      color11 = "#868686";
      color12 = "#727272";
      color13 = "#AEAEAE";
      color14 = "#4A4A4A";
      color15 = "#7C7C7C";
      foreground = "#474747";
      background = "#CCCCCC";
      selection_foreground = foreground;
      selection_background = color5;
      cursor = color4;
      url_color = color10;
    };

    # from https://github.com/e-ink-colorscheme/e-ink.kitty/blob/main/E-Ink-Dark.conf
    imitate-eink-dark = rec {
      ordering = "ansi";
      color0 = "#333333";
      color1 = "#CCCCCC";
      color2 = "#686868";
      color3 = "#7C7C7C";
      color4 = "#868686";
      color5 = "#5E5E5E";
      color6 = "#B8B8B8";
      color7 = "#A4A4A4";
      color8 = "#A4A4A4";
      color9 = "#CCCCCC";
      color10 = "#686868";
      color11 = "#7C7C7C";
      color12 = "#868686";
      color13 = "#5E5E5E";
      color14 = "#B8B8B8";
      color15 = "#868686";
      foreground = "#C2C2C2";
      background = "#333333";
      selection_foreground = foreground;
      selection_background = "#545454";
      cursor = color4;
      url_color = color10;
    };

    # Based on Base16 Grayscale with white/black fg bg
    # Scheme: Alexandre Gavioli (https://github.com/Alexx2/)
    # https://github.com/chriskempson/base16-xresources/blob/master/base16-grayscale.light.256.xresources
    eink-light = rec {
      ordering = "ansi";
      color0 = "#101010";
      color1 = "#7c7c7c";
      color2 = "#8e8e8e";
      color3 = "#a0a0a0";
      color4 = "#686868";
      color5 = "#747474";
      color6 = "#868686";
      color7 = "#b9b9b9";
      color8 = "#525252";
      color9 = "#7c7c7c";
      color10 = "#8e8e8e";
      color11 = "#a0a0a0";
      color12 = "#686868";
      color13 = "#747474";
      color14 = "#868686";
      color15 = "#f7f7f7";
      # Not used here
      # color16=#999999
      # color17=#5e5e5e
      # color18=#252525
      # color19=#464646
      # color20=#ababab
      # color21=#e3e3e3
      # Override with higher contrast
      foreground = "#000000";
      background = "#ffffff";
      #foreground= "#464646";
      #background= "#f7f7f7";
      selection_foreground = "#464646";
      selection_background = "#f7f7f7";
      cursor = "#464646";
      url_color = color10;
    };
  };

  _tests = with tests; suite {
    hexChannels =
      expect.eq (hexChannels "#88C0D0") { r = 136; g = 192; b = 208; };

    mixColors = {
      ends = expect.eq [ (mixColors "#000000" "#FFFFFF" 0.0) (mixColors "#000000" "#FFFFFF" 1.0) ] [ "#000000" "#FFFFFF" ];
      half = expect.eq (mixColors "#000000" "#FFFFFF" 0.5) "#808080";
      nordMidnight = expect.eq (mixColors "#1A1D23" "#3B4252" 0.5) "#2B303B";
    };

    cssRgba = expect.eq (cssRgba "#88C0D0" 0.2) "rgba(136, 192, 208, 0.200000)";

    isLightScheme = {
      nord = expect.eq (isLightScheme schemes.nord) false;
      nordMidnight = expect.eq (isLightScheme schemes.nord-midnight) false;
      nordLight = expect.eq (isLightScheme schemes.nord-light) true;
      einkLight = expect.eq (isLightScheme schemes.eink-light) true;
      einkDark = expect.eq (isLightScheme schemes.imitate-eink-dark) false;
    };

    onGround = {
      midnight = expect.eq (onGround "midnight" schemes.nord) schemes.nord-midnight;
      nord = expect.eq (onGround "nord" schemes.nord-midnight) schemes.nord;
      othersKeepTheirs =
        expect.eq
          (map (scheme: (onGround "midnight" scheme).background)
            (with schemes; [ nord-light nord-eink eink-light imitate-eink-dark ]))
          (map (scheme: scheme.background)
            (with schemes; [ nord-light nord-eink eink-light imitate-eink-dark ]));
    };

    toNordPalette = {
      nord =
        expect.eq
          (toNordPalette schemes.nord)
          { nord0 = "#2E3440"; nord1 = "#3B4252"; nord2 = "#434C5E"; nord3 = "#4C566A";
            nord4 = "#D8DEE9"; nord5 = "#E5E9F0"; nord6 = "#ECEFF4"; nord7 = "#8FBCBB";
            nord8 = "#88C0D0"; nord9 = "#81A1C1"; nord10 = "#5E81AC"; nord11 = "#BF616A";
            nord12 = "#D08770"; nord13 = "#EBCB8B"; nord14 = "#A3BE8C"; nord15 = "#B48EAD";
            background = "#2E3440"; foreground = "#D8DEE9"; light = false; };
      midnightBackground =
        expect.eq (toNordPalette schemes.nord-midnight).background "#1A1D23";
      einkLight =
        expect.eq
          (toNordPalette schemes.eink-light)
          { nord0 = "#ffffff"; nord1 = "#f7f7f7"; nord2 = "#b9b9b9"; nord3 = "#525252";
            nord4 = "#000000"; nord5 = "#101010"; nord6 = "#101010"; nord7 = "#868686";
            nord8 = "#868686"; nord9 = "#686868"; nord10 = "#686868"; nord11 = "#7c7c7c";
            nord12 = "#7c7c7c"; nord13 = "#a0a0a0"; nord14 = "#8e8e8e"; nord15 = "#747474";
            background = "#ffffff"; foreground = "#000000"; light = true; };
    };

    toOrderedHashedColorList = 
      expect.eq
        (toOrderedHashedColorList schemes.nord) 
        [ "#2E3440" "#3B4252" "#434C5E" "#4C566A" "#D8DEE9" "#E5E9F0" "#ECEFF4" "#8FBCBB"
          "#88C0D0" "#81A1C1" "#5E81AC" "#BF616A" "#D08770" "#EBCB8B" "#A3BE8C" "#B48EAD" ];

    mapSchemeReordered =
      expect.eq
        (mapSchemeReordered i0x [1 11 14 13 9 15 8 5 3 11 14 13 9 15 7 6] schemes.nord)
        { 
           color0 = "0x3B4252";
           color1 = "0xBF616A";
           color2 = "0xA3BE8C";
           color3 = "0xEBCB8B";
           color4 = "0x81A1C1";
           color5 = "0xB48EAD";
           color6 = "0x88C0D0";
           color7 = "0xE5E9F0";
           color8 = "0x4C566A";
           color9 = "0xBF616A";
           color10 = "0xA3BE8C";
           color11 = "0xEBCB8B";
           color12 = "0x81A1C1";
           color13 = "0xB48EAD";
           color14 = "0x8FBCBB";
           color15 = "0xECEFF4";
        };

    forKitty =
      expect.eq
        (forKitty schemes.nord)
        (_b_ ''
          foreground #D8DEE9
          background #2E3440
          selection_foreground #2E3440
          selection_background #ECEFF4
          url_color #5E81AC
          cursor #D8DEE9
          color0 #3B4252
          color1 #BF616A
          color10 #A3BE8C
          color11 #EBCB8B
          color12 #81A1C1
          color13 #B48EAD
          color14 #8FBCBB
          color15 #ECEFF4
          color2 #A3BE8C
          color3 #EBCB8B
          color4 #81A1C1
          color5 #B48EAD
          color6 #88C0D0
          color7 #E5E9F0
          color8 #4C566A
          color9 #BF616A
        '');

    forAlacritty =
      expect.eq
        (forAlacritty schemes.nord)
        { bright = { black = "0x4C566A";
                    blue = "0x81A1C1";
                    cyan = "0x8FBCBB";
                    green = "0xA3BE8C";
                    magenta = "0xB48EAD";
                    red = "0xBF616A";
                    white = "0xECEFF4";
                    yellow = "0xEBCB8B"; };
          cursor = { cursor = "0xD8DEE9";
                    text = "0x2E3440"; };
          dim = { black = "0x373e4d";
                  blue = "0x68809a";
                  cyan = "0x6d96a5";
                  green = "0x809575";
                  magenta = "0x8c738c";
                  red = "0x94545d";
                  white = "0xaeb3bb";
                  yellow = "0xb29e75"; };
          normal = { black = "0x3B4252";
                    blue = "0x81A1C1";
                    cyan = "0x88C0D0";
                    green = "0xA3BE8C";
                    magenta = "0xB48EAD";
                    red = "0xBF616A";
                    white = "0xE5E9F0";
                    yellow = "0xEBCB8B"; };
          primary = { background = "0x2E3440";
                      dim_foreground = "0xa5abb6";
                      foreground = "0xD8DEE9"; };
          search = { matches = { background = "0x8FBCBB";
                                foreground = "0x2E3440"; }; };
          selection = { background = "0xECEFF4";
                        text = "0x2E3440"; };
          vi_mode_cursor = { cursor = "0xD8DEE9";
                            text = "0x2E3440"; }; };

    forMako =
      expect.eq
        (forMako schemes.nord)
        { background-color = "#ECEFF4";
          text-color = "#3B4252";
          border-color = "#81A1C1"; };

    forNixOnDroidNord =
      expect.eq
        (forNixOnDroid schemes.nord)
        { background = "#2E3440";
          color0 = "#3B4252";
          color1 = "#BF616A";
          color2 = "#A3BE8C";
          color3 = "#EBCB8B";
          color4 = "#81A1C1";
          color5 = "#B48EAD";
          color6 = "#88C0D0";
          color7 = "#E5E9F0";
          color8 = "#4C566A";
          color9 = "#BF616A";
          color10 = "#A3BE8C";
          color11 = "#EBCB8B";
          color12 = "#81A1C1";
          color13 = "#B48EAD";
          color14 = "#8FBCBB";
          color15 = "#ECEFF4";
          cursor = "#D8DEE9";
          foreground = "#D8DEE9"; };

    forNixOnDroidNordLight =
      expect.eq
        (forNixOnDroid schemes.nord-light)
        { background = "#ECEFF4";
          color0 = "#E5E9F0";
          color1 = "#BF616A";
          color2 = "#A3BE8C";
          color3 = "#EBCB8B";
          color4 = "#81A1C1";
          color5 = "#B48EAD";
          color6 = "#88C0D0";
          color7 = "#3B4252";
          color8 = "#4C566A";
          color9 = "#BF616A";
          color10 = "#A3BE8C";
          color11 = "#EBCB8B";
          color12 = "#81A1C1";
          color13 = "#B48EAD";
          color14 = "#8FBCBB";
          color15 = "#2E3440";
          cursor = "#434C5E";
          foreground = "#434C5E"; };

    forNixOnDroidEink =
      expect.eq
        (forNixOnDroid schemes.eink-light)
        { background = "#ffffff";
          color0 = "#101010";
          color1 = "#7c7c7c";
          color10 = "#8e8e8e";
          color11 = "#a0a0a0";
          color12 = "#686868";
          color13 = "#747474";
          color14 = "#868686";
          color15 = "#f7f7f7";
          color2 = "#8e8e8e";
          color3 = "#a0a0a0";
          color4 = "#686868";
          color5 = "#747474";
          color6 = "#868686";
          color7 = "#b9b9b9";
          color8 = "#525252";
          color9 = "#7c7c7c";
          cursor = "#464646";
          foreground = "#000000"; };


  };
}

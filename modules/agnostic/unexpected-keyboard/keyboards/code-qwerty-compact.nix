{ uklib, typed, ... }:

with typed;
with uklib;

let
  codes' = codes.withAliases {
    switch_to_base = "switch_to_layout_Code_QWERTY_Compact";
    switch_to_wm = wmLayoutSwitch "Flotilla_WM";
    # Note: These rely on the order of the variants as emitted by `indexPrefixedAttrs`
    # to switch to imported layout by index.
    switch_to_C0Mods = "switch_to_layout_Code_QWERTY_Compact_0_C0Mods";
    switch_to_splitPG = "switch_to_layout_Code_QWERTY_Compact_1_splitPE";
    switch_to_splitPE = "switch_to_layout_Code_QWERTY_Compact_2_splitPG";
    switch_to_splitLG = "switch_to_layout_Code_QWERTY_Compact_3_splitLE";
    switch_to_splitLE = "switch_to_layout_Code_QWERTY_Compact_4_splitLG";
    switch_to_keys29T = "switch_to_layout_Code_QWERTY_Compact_5_keys29T";
    switch_to_keys29R = "switch_to_layout_Code_QWERTY_Compact_6_keys29R";
    switch_to_splitPMk2 = "switch_to_layout_Code_QWERTY_Compact_7_splitPMk2";
    switch_to_splitLMk2 = "switch_to_layout_Code_QWERTY_Compact_8_splitLMk2";
  };
in

with codes';

let
  macros =
    typed.recursiveMergeAttrsList
      (mapAttrsToList mkCardinal
        (with _; with kv; {
          show_termux_sidebar = (m "⌁" [(k ctrl) (k alt) (k shift) (k right)]);
          new_termux_terminal = (m "" [(k ctrl) (k alt) (k c)]);
          next_termux_terminal = (m "→" [(k ctrl) (k alt) (k n)]);
          prev_termux_terminal = (m "←" [(k ctrl) (k alt) (k p)]);
          next_tmux_window = (m "▸" [(k ctrl) (k a) (k n)]);
          prev_tmux_window = (m "◂" [(k ctrl) (k a) (k p)]);
          move_terminal = (m "⇅" [(k ctrl) (k alt) (k shift) (k f)]);
          hide_keyboard = (m "󰌐" [(k ctrl) (k alt) (k "k")]);
          tmux_zoom = (m "⛶" [(k ctrl) (k a) (k z)]);
          tmux_descend = (m "↑" [(k ctrl) (k a) (k ctrl) (k t)]);
          tmux_ascend = (m "↓" [(k ctrl) (k a) (k ctrl) (k g)]);
          tmux_session_picker = (m "⎆" [(k ctrl) (k a) (k g)]);
          tmux_split_horizontal = (m "╌" [(k ctrl) (k a) (k "S")]);
          tmux_split_vertical = (m "¦" [(k ctrl) (k a) (k "|")]);
          tmux_resize_up = (m "△" [(k ctrl) (k a) (k up)]);
          tmux_resize_down = (m "▽" [(k ctrl) (k a) (k down)]);
          tmux_resize_left = (m "◁" [(k ctrl) (k a) (k left)]);
          tmux_resize_right = (m "▷" [(k ctrl) (k a) (k right)]);
        }));
in {
  name = "Code QWERTY Compact";
  bottomRow = false;
  includeDefaultVariants = false;  # Added back manually as part of the ordered variants below.
  variants =
    let
      addSwitchToBase = updateKey 2 3 (setCardinal.nw ((kv.k _.switch_to_base) // {legend = "⟲";}));

      modCol =
        K "⎋" c.esc nw.tab ne."`" sw."~"
        _ "✲" c.ctrl "❖" sw.meta "⌥" ne.alt "▤" nw.fn
        _ c.shift
        K;

      withModCol = colI: precompose [
        (insertCol colI modCol)
      ];

      modGridL = { paddingL, ... }:
        K 1 paddingL "⎋" c.esc nw.tab ne."`" sw."~"
        _ 1 paddingL "✲" c.ctrl "❖" sw.meta "⌥" ne.alt "▤" nw.fn
        K;

      modGridR = { gap, ...}:
        let centralGap = gap - 2;
        in 
          K 1 centralGap n.up w.left e.right s.down
          _ 1 centralGap c.shift
          K;

      removeCursorKey = deleteKey 2 9;

      removeCursorAndPunctuationKeys = precompose [
        removeCursorKey
        (deleteKey 2 8)
      ];

      returnOverCursorKey = precompose [
        removeCursorKey
        (updateKey 2 9 (addWidth 1))
      ];

      movePunctuationToL = updateKey 1 8 (precompose [
        (setCardinal.se (kv.k _.";"))
        (setCardinal.sw (kv.k _.":"))
        # Omni's send mode toggle gives its south-east corner to ";" here and sits south, between the two.
        (setCardinal.s ((kv.k _.omni_send_toggle) // {legend = "";}))
      ]);

      movePunctuationToM = updateKey 2 6 (precompose [
        (setCardinal.se (kv.k _.","))
        (setCardinal.sw (kv.k _."."))
        (setCardinal.ne (kv.k _."?"))
      ]);

      movePunctuationToN = updateKey 2 5 (precompose [
        (setCardinal.se (kv.k _."<"))
        (setCardinal.sw (kv.k _.">"))
        clearCardinal.ne
      ]);

      movePunctuationToB = updateKey 2 4 (precompose [
        (setCardinal.ne (kv.k _."/"))
      ]);

      withSplitSpace = {gap, paddingL, paddingR, ...} @ args:
        precompose [
          (updateKey 2 5 (addShift paddingR))
          (insertKey 2 5 (K gap paddingL w.cur_l  " " c.spc  e.cur_r K))
        ];

      withUnderSpace = {gap, paddingL, paddingR, ...} @ args:
        precompose [
          (updateKey 2 5 (addShift (gap + paddingL + paddingR)))
          (insertRow 3 {
            height = 0.65;
            keys = [
              (K 5 0 w.cur_l  " " c.spc  e.cur_r K)
              (K 5 (gap + paddingL + paddingR) w.cur_l  " " c.spc  e.cur_r K)
            ];
          })
        ];

      withoutModRow = (deleteRow 3);

      # Add modifier keys to split layouts and handle padding the split if necessary
      # Use as 'mod' arguments to mkSplit
      Mods = {
        Empty = {gap, paddingL, paddingR, ...}: precompose [
          (updateKey 0 5 (addShift (gap + paddingL + paddingR)))
          (updateKey 1 5 (addShift (gap + paddingL + paddingR)))
        ];

        Col = colI: {gap, ...}: precompose [
          (updateKey 0 5 (addShift gap))
          (updateKey 1 5 (addShift gap))
          (withModCol colI)
        ];

        Grid = {gap, paddingL, paddingR, ...} @ args: precompose [
          returnOverCursorKey
          (updateKey 0 5 (addShift paddingR))
          (updateKey 1 5 (addShift paddingR))
          (insertCol 5 (modGridL args))
          (insertCol 6 (modGridR args))
        ];

      };

      mkSplit = {gap, paddingL, paddingR, mods} @ args:
        precompose [
          addSwitchToBase
          withoutModRow
          (withSplitSpace args)
          (mods args)
          fitWidth
        ];

      mkSplitMk2 = {gap, paddingL, paddingR, mods} @ args:
        precompose [
          addSwitchToBase
          withoutModRow
          (withUnderSpace args)
          (mods args)
          fitWidth
        ];

      # Add mods down the left side and remove duplicates on the old column-0
      # Split layout with empty middle row for landscape mode.
      C0Mods = precompose [
        addSwitchToBase
        (setKey 3 0 (K "❖" c.meta K))
        (swapKeys 3 0 3 1)  # alt-meta not meta-alt
        (updateKey 3 2 (addWidth 1)) # space fills width
        (withModCol 0)
        fitWidth
      ];

      portraitArgs = {
        gap = 2;
        paddingL = 0.2;
        paddingR = 0.2;
      };

      landscapeArgs = {
        gap = 6;
        paddingL = 0.5;
        paddingR = 0.5;
      };

      mkLandscapeSplit = mods: mkSplit (landscapeArgs // {mods = mods;});
      mkPortraitSplit = mods: mkSplit (portraitArgs // {mods = mods;});
      mkLandscapeSplitMk2 = mods: mkSplitMk2 (landscapeArgs // {mods = mods;});
      mkPortraitSplitMk2 = mods: mkSplitMk2 (portraitArgs // {mods = mods;});

      applyLefty = f: precompose [
        addSwitchToBase
        f 
        (Variants.lefty 2.0)
      ];

      applyRighty = f: precompose [
        addSwitchToBase
        f 
        (Variants.righty 2.0)
      ];

      # 29-key gherkin-like layout with 1.8-u spacebar and tiny trackball key or cursored enter key
      Keys29 = {
        cursorMode,  # "trackball" or "return"
        trackballWidth ? 0.2,
      }: precompose ([
        addSwitchToBase
        withoutModRow
        movePunctuationToL
        movePunctuationToM
        movePunctuationToN
        movePunctuationToB
        (withSplitSpace { gap = 2; paddingL = 0; paddingR = 0; })
        removeCursorAndPunctuationKeys
      ]
      ++ (optionals (cursorMode == "trackball") [
        (updateKey 2 8 (shrinkWidth trackballWidth))
        (insertKey 2 8 (K trackballWidth "⊙" c.removed " " n.up " " w.left " " e.right " " s.down K))
      ])
      ++ (optionals (cursorMode == "return") [
        (updateKey 2 8 (precompose [
          (setCardinal.n (kv.k _.up))
          (setCardinal.s (kv.k _.down))
          (setCardinal.e (kv.k _.right))
          (setCardinal.w (kv.k _.left))
        ]))
      ]));

    in 

    # Emit the variants in the order below.
    indexPrefixedAttrs [
      { inherit C0Mods; } # Default layout with modifier keys in column 0.
      { splitPE = mkPortraitSplit Mods.Empty; } # Portrait split layout with empty centre.
      { splitPG = mkPortraitSplit Mods.Grid; } # Portrait split layout with modifier keys centre.
      { splitLE = mkLandscapeSplit Mods.Empty; } # Landscape split layout with empty centre.
      { splitLG = mkLandscapeSplit Mods.Grid; } # Landscape split layout with modifier keys centre.
      { keys29T =  Keys29 { cursorMode = "trackball"; }; } # 29-key layout with trackball key.
      { keys29R = Keys29 { cursorMode = "return"; }; } # 29-key layout with cursored return key.
      { splitPMk2 = mkPortraitSplitMk2 Mods.Empty; } # Landscape split layout with under spaces empty centre.
      { splitLMk2 = mkLandscapeSplitMk2 Mods.Empty; } # Landscape split layout with under spaces empty centre.
      # Below: disabled generation of layout variants to avoid clutter.
      # { L = applyLefty id; } # Left-aligned one-handed layout.
      # { R = applyRighty id; } # Right-aligned one-handed layout.
      # { C0ModsL = applyLefty C0Mods; } # Left-aligned layout with modifier keys in column 0.
      # { C0ModsR = applyRighty C0Mods; } # Right-aligned layout with modifier keys in column 0.
      # { splitP0 = mkPortraitSplit (Mods.Col 0); } # Portrait split layout with modifier keys in column 0.
      # { splitP5 = mkPortraitSplit (Mods.Col 5); } # Portrait split layout with modifier keys in column 5 and empty centre.
      # { splitL0 = mkLandscapeSplit (Mods.Col 0); } # Landscape split layout with modifier keys in column 0.
      # { splitL5 = mkLandscapeSplit (Mods.Col 5); } # Landscape split layout with modifier keys in column 5 and empty centre.
    ];

  rows = map (row: row // {height = 0.65;}) [{
    keys =
      K nw."`"      ne."1"
              c.q
        sw."~"      "⎋" se.esc
      _
        nw."!"      ne."2"
              c.w
        sw."@"      "⌖" se.center_both
      _
        "" nw.toggle_mounted_terminal  ne."3"  # nf-fa-terminal (U+F120), bundled FiraCode Nerd Font Mono.
              c.e
        sw."#"      "⏛" se.center_vertical
      _
        nw."£"      ne."4"
              c.r
        sw."$"      "⎅" se.center_horizontal
      _
        "↥" nw.snap_top ne."5"
              c.t
        sw."%"      "⇹" se.fill_width
      _
        "⟷" nw.switch_to_splitPMk2   ne."6"
              c.y
        sw."^"      "⟷" se.switch_to_splitPG
      _
        "⟺" nw.switch_to_splitLMk2   ne."7"
              c.u
        sw."&"      "⟺" se.switch_to_splitLG
      _
        "↧" nw.snap_bottom  ne."8"
              c.i
        sw."*"      "⥺" se.switch_to_C0Mods
      _
        "⛶" nw.floating_move  ne."9"
              c.o
        sw."("     se.")"
      _
        "∞" nw.toggle_persistence   ne."0"
              c.p
        "⎋" sw.esc  "➟" se.floating_enable_passthrough
      K;
  }

  {
    keys =
      K
        nw.tab     ne.shift
              c.a
        "⇤" sw.snap_left  "✲" se.ctrl
      _
        "⎆" macros.nw.tmux_session_picker
              "⇡" n.wm_workspace_up
        "⇠" w.wm_workspace_previous  c.s  "⇢" e.wm_workspace_next
              "⇣" s.wm_workspace_down
                    "⌥" se.alt
      _
              "" n.wm_move_up  "⛶" macros.ne.tmux_zoom
        "" w.wm_move_left  c.d  "" e.wm_move_right
              "" s.wm_move_down
                    "❖" se.meta
      _
        "⇅" macros.nw.move_terminal
              "" n.wm_focus_up  "⇡" ne.wm_open_terminal
        "" w.wm_focus_left  c.f  "" e.wm_focus_right
              "" s.wm_focus_down
        "WM" sw.switch_to_wm  "▤" se.fn
      _
                                        "△" macros.n.tmux_resize_up ne."-"
         "◁" macros.w.tmux_resize_left  c.g "▷" macros.e.tmux_resize_right
         sw."_"                         "▽" macros.s.tmux_resize_down
      _
              "¦" macros.n.tmux_split_vertical ne."="
              c.h                              "╌" macros.e.tmux_split_horizontal 
        sw."+"
      _

        "" nw.telepath_toggle  # nf-fa-eye (U+F06E): Telepath listens / stops.
              c.j
        sw."{"       se."}"
      _
        "󰨖" nw.subtext_toggle  ne."'"  # nf-md-subtitles (U+F0A16): Subtext input on/off.
                c.k
              "󰌐" macros.s.hide_keyboard
        sw."["       se."]"
      _
        "" nw.lifetail_toggle  ne."\""  # nf-fa-microphone (U+F130): Lifetail input on/off.
                c.l
        "⌥" sw.alt   "" se.omni_send_toggle  # nf-fa-paper_plane (U+F1D8): Omni send mode on/off.
      _
        nw.shift     ne.del
                c.bsp
        "✲" sw.ctrl  "⇥" se.snap_right
    K;
  }

  {
    keys =
      K
        "⊙" nw.switch_to_keys29T ne."|"
              c.z
        sw."\\"         "⇝" macros.se.show_termux_sidebar
      _
        "⌨" nw.flotilla_shortcuts ne.cut
              c.x
        sw.bwd       se.fwd
      _
          "" n.wm_hide_all  ne.copy
              c.c
        sw.config  "" macros.se.new_termux_terminal
      _
          "󰞒" n.wm_minimize_all  ne.paste
              c.v
                      se.pastePlain
      _
        "◂" macros.nw.prev_tmux_window  "↑" macros.n.tmux_descend  "▸" macros.ne.next_tmux_window
              c.b
        "←" macros.sw.prev_termux_terminal  "↓" macros.s.tmux_ascend  "→" macros.se.next_termux_terminal
      _
        "" n.wm_restore_all  ne."?"
              c.n
        sw."/"      
      _
                    ne.":"
              c.m
        sw."<"      se.">"
      _
                    ne.";"
              c."."
        sw.","
      _
                  n.up
          w.left        e.right
                  s.down
      _
        "⤡" nw.floating_resize  ne.action
                c.enter

      K;
  }

  {
    keys =
      K
                  "❖" ne.meta
            "✲" c.ctrl
      _
        "ℕ" nw._123    "▤" ne.fn
              "⌥" c.alt

      _ 8

          w.cur_l  " " c.spc  e.cur_r

      K;
  }];
}

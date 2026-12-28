# Omni / Flotilla control layouts

**All ten generated Code QWERTY Compact layouts** retain their existing gestures:

- **F ↙ → WM** opens `Flotilla WM`.
- **F ↗ → ⇡** uses Omni's `wm_open_terminal`, replacing the Ctrl+Alt+F macro.
  This is a semantic coordinator action, not text/key events sent to the editor.
  With Flotilla running, Omni enrolled with command access, and NOD enrolled with
  its default-window factory, it opens a NOD float even while another app is focused.
  It uses NOD's configured command. It requires the selected manager; it is **not**
  a manager-independent Android intent in Local mode.
- **C ↘ → ** creates a new docked terminal tab (Ctrl+Alt+C), not a new float.
  It requires NOD's docked activity; F ↗ remains the manager's new-float action.
- **F ↖ → ⇅** moves the current NOD session between docked and floating (Ctrl+Alt+Shift+F).
- **K ↓ → 󰌐** toggles/hides the keyboard from NOD (Ctrl+Alt+K).
  Both are NOD shortcuts and require NOD focus; the latter normally hides the
  already-visible keyboard, but is technically NOD's toggle action.
- **D** uses solid shafted arrows **   ** for moving windows; **F** uses
  thin chevrons **   ** for focus. Directions and Fn stay in place.
  G retains its hollow tmux-resize triangles. E ↖ remains the mounted-terminal key.
- **L ↖ → ** turns Omni's Lifetail input on and off (`lifetail_toggle`, Omni 1.33.43+). While it is on,
  what Lifetail hears is typed into the field as it is heard, and corrected when each utterance's final
  text lands; the glyph is lit. Set the daemon in Omni → Settings → Lifetail (a
  `lifetail://pair?server=…&token=…` link, or the server and token). An older Omni has no such key.
- **K ↖ → 󰨖** turns Subtext input on and off (`subtext_toggle`, Omni 1.33.92+, and the Subtext app 0.1.1+). While it is
  on, what Subtext hears, or reads from the lips, is typed into the field and corrected as it changes; the glyph is lit.
  An older Omni has no such key and types the key's name instead.
- **J ↖ → ** has Telepath listen, and stop listening (`telepath_toggle`, Omni 1.33.100+, and the Telepath app): the
  press on its eye. What you say is for the phone to do, and is not typed. The glyph is lit while its microphone is
  open (Telepath 0.1.13+). An older Omni has no such key and types the key's name instead.
- **L ↘ → ** turns Omni's send mode on and off (`omni_send_toggle`, Omni 1.33.51+). While it is on, what is
  typed goes to an Omni relay (`omni serve`) for the device set in Omni → Settings → Relay, and nothing is typed
  into the phone; the glyph is lit. An older Omni has no such key and types the key's name instead. In the
  29-key layouts, where L's lower corners are **:** and **;**, the toggle is **L ↓** (south, between them).
- **C ↑ → **, **V ↑ → 󰞒**, **N ↑ → ** hide, minimize, and restore windows.
  Minimize uses Nerd Font `md-arrow_collapse_down` (U+F0792), not an underline.

**Show is not Restore.** Flotilla's `windows.hide` sets a workspace-hidden flag;
`windows.show` clears it. `windows.restore` unminimizes windows without clearing
that flag. Omni currently lacks the `wm_show_all` semantic key and dispatch
mapping (tracked by **android-utils:bd-9d9e82**). C ↓ is reserved for ** Show**,
but deliberately remains unbound until that Android-side support ships; an
invented XML key would not provide recovery.

## Control deck

Import `Flotilla WM` **and** `Flotilla WM (Arrows)` with your usual compact layouts.
Named switching only finds layouts that are installed in Omni's layout list.

| Region | Action |
|---|---|
| Top 1–9 | Select workspace by its configured position |
| South swipe on 1–9 | Send the selected window to that workspace |
| Focus pad | Directional focus, through the selected manager |
| Move pad | Directional move/swap, through the selected manager |
| Resize pad | Resize using Flotilla's default Ctrl+Alt+Shift+arrow bindings |
| WS− / WS+ | Previous/next workspace, through the selected manager |
| North / south on WS− or WS+ | The space north or south on Flotilla's grid of spaces (one per Harbour page; Omni 1.33.39+, Flotilla 0.1.32+) |
| Four live slots | Flotilla slots 1, 2, 3, 5; defaults WM, Tile, Full, Pin |
|  / south 󰞒 /  | Hide / minimize / restore; not terminal-session closure or Show |
| Bottom ABC / Portrait / Landscape | Explicit configurable keyboard return layouts |
| Arrows / Swipes | Toggle compact swipe pads versus individual tap arrows |
| Term+ | Same semantic new-float action as F ↗ |
| Term+ ↖ / ↗ / ↓ | Mounted terminal / keyboard screen picker / keyboard dock toggle |

**Important distinction:** numeric workspace keys and Resize are shortcut macros,
not new Omni protocol events. They require a focused Flotilla-aware client such as
NOD and the standard Flotilla key bindings. They are not guaranteed to operate over
arbitrary apps, and can reach the focused app when it does not consume them. The
semantic focus/move, WS−/WS+, visibility, Term+ and live-slot keys do not need a NOD
InputConnection. Arbitrary-app-safe numeric/resize keys would require new Omni
semantic actions (or explicitly configuring Flotilla's twelve existing slots).
Do not enable Accessibility merely to try to make injected IME macros global.

Only existing workspaces can be selected. Flotilla ships three initially; 4–9 do
not create workspaces. Sending a window changes its membership, not workspace order.
BSP move swaps/repositions according to Flotilla policy. Attached keyboard terminals
remain client-owned. Slots show the **live labels from your Flotilla configuration**;
the layout does not overwrite their assignments. No Close key is added by default.

The tap-arrow variant is taller, with three columns (Focus / Move / Size) and four
direction rows, useful when gestures are inconvenient. It retains the same return
row; it is not a separate configured typing default or an automatically remembered
previous layout.

## Return destinations

```nix
services.unexpected-keyboard.wmReturnLayouts = [
  { label = "ABC"; layout = "Code QWERTY Compact (5_keys29T)"; }
  { label = "Wide"; layout = "Code QWERTY Compact (8_splitLMk2)"; }
];
```

One to four destinations are supported. Names must exactly identify imported
layouts; short labels fit best. Defaults are base compact, portrait split Mk2 and
landscape split Mk2. Existing compact variant names and indices are unchanged.

Regenerate/export with `cltv config keyboard unexpected` after making the generated
files available through your normal `cltv switch` workflow. Import/reimport the
changed compact XML and both WM XMLs in Omni. No system switch, device preferences,
integration grants or Flotilla YAML are changed by editing these sources.

## Other NOD / Omni keys: placement proposals

These are proposals, not silent additions to the typing layout:

| Existing action not previously placed here | Proposed gesture | Notes |
|---|---|---|
| `floating_other_screen`: keyboard display/pane picker | O ↖ is already keyboard move; use O ↑ | Implemented on Term+ ↗ in the WM deck; does not move a terminal. |
| `toggle_floating_docked`: keyboard float/dock | O ↓ | Implemented on Term+ ↓; different from NOD session docking. |
| `floating_disable_passthrough`: make keyboard interactive again | P ↑ | Useful counterpart to P ↘, though an untouchable keyboard needs its recovery surface. |
| Flotilla slots 4 / 6 | WM deck secondary gestures | Defaults Float / Balance; keep live slot labels if added. |
| Flotilla slots 7 / 8 / 9 | Separate optional advanced deck | Defaults Close / Hide keyboard / Show keyboard; avoid accidental Close or hiding the controls themselves. |

Already covered: new float (F ↗), new docked tab (C ↘), mounted terminal (E ↖), previous/next tab
(B ↙/↘), tab switcher (Z ↘), paste (V ↗), keyboard move/resize, persistence,
centering/snapping, focus/move arrows, and manager visibility. No invented
`nod_*` key names or arbitrary intent strings are emitted.

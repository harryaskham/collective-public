# Opens a new terminal in a Suplex window (alt-enter), or one of the system's where
# Suplex can't open. Packaged by the WM module with explicit runtime dependencies.
set -euo pipefail

terminal() {
    if [[ $(uname) == Darwin ]]; then
        exec /usr/bin/osascript -e 'tell application "Ghostty" to activate' -e 'tell application "Ghostty" to new window'
    fi
    ghostty || kitty || xterm
    exit
}

if [[ $(uname) != Darwin ]]; then
    # A second launch opens a new window in the copy that is running.
    if command -v suplex-linux >/dev/null && suplex-linux; then exit 0; fi
    terminal
fi

# On a Mac the running app is asked at its command socket. (`open` would only
# bring it to the front, or jump to another space that has its windows.)
socket=${SUPLEX_CONTROL_SOCKET:-$HOME/Library/Application Support/Suplex/control.sock}
windows() {
    yabai -m query --windows id,app 2>/dev/null \
        | jq -r '.[] | select(.app | startswith("Suplex")) | .id' | sort || true
}

# Suplex says a line back, or nothing where it isn't running.
ask() {
    printf '%s\n' "$1" | /usr/bin/nc -U -w 5 "$socket" 2>/dev/null || true
}

# The window opens on the display in use, as Ghostty's does, in front and with the
# keys. What is typed before its terminal is there is typed into it once it is.
display=$(yabai -m query --displays --display 2>/dev/null | jq -r '.id // empty' || true)
answer=$(ask "$(jq -nc --arg display "$display" \
    '{op: "link", url: "suplex://new/terminal"} + (if $display == "" then {} else {display: ($display | tonumber)} end)')")
if jq -e '.ok == true' >/dev/null 2>&1 <<<"$answer"; then
    # (Still reading its fleet: the window comes once it has.)
    if jq -e '.waits == true' >/dev/null <<<"$answer"; then /usr/bin/open -a Suplex 2>/dev/null || true; fi
    # (Suplex comes to the front by itself; asked of yabai too, which knows it by the same number.)
    new=$(jq -r '.number // 0' <<<"$answer")
    if [[ $new -gt 0 ]]; then yabai -m window --focus "$new" 2>/dev/null || true; fi
    exit 0
fi

# A Suplex from before suplex:// links (22 Dec 2026) is asked for its New Window, which
# shows what window.opens says. To go once every Mac runs a later one.
before=$(windows)
label="suplex-alt-enter-$$"
display=$(yabai -m query --displays --display 2>/dev/null | jq -r '.index // empty' || true)
if [[ -n $display ]]; then
    yabai -m rule --add --one-shot label="$label" app="^Suplex" display="^$display" 2>/dev/null || true
fi

answer=$(ask '{"op":"action","id":"new-window"}')
if ! jq -e '.ok == true' >/dev/null 2>&1 <<<"$answer"; then
    yabai -m rule --remove "$label" 2>/dev/null || true
    # Not running (it opens with the windows it had), or not installed.
    /usr/bin/open -a Suplex 2>/dev/null && exit 0
    terminal
fi

# Suplex doesn't come to the front by itself: give the new window the keys.
for _ in {1..20}; do
    new=$(comm -13 <(printf '%s\n' "$before") <(windows) | tail -n 1)
    if [[ -n $new ]]; then
        yabai -m window --focus "$new" 2>/dev/null || true
        exit 0
    fi
    sleep 0.1
done
yabai -m rule --remove "$label" 2>/dev/null || true
/usr/bin/open -a Suplex

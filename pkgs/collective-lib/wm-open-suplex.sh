# Opens a new Suplex window (alt-enter), or a terminal where Suplex can't open.
# What the window shows is Suplex's own setting (window.opens): as made, a new
# terminal. Packaged by the WM module with explicit runtime dependencies.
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

before=$(windows)
# The window opens on the display in use, as Ghostty's does.
label="suplex-alt-enter-$$"
display=$(yabai -m query --displays --display 2>/dev/null | jq -r '.index // empty' || true)
if [[ -n $display ]]; then
    yabai -m rule --add --one-shot label="$label" app="^Suplex" display="^$display" 2>/dev/null || true
fi

answer=$(printf '{"op":"action","id":"new-window"}\n' | /usr/bin/nc -U -w 5 "$socket" 2>/dev/null || true)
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

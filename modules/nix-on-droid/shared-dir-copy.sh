# shellcheck shell=bash
# For an activation script (set -eu, pipefail), by `termux.sharedDir.copy`.

# copy_to_shared_dir <source> <destination>: a file or a folder is put at <destination>, over what is there. Files that
# only the destination has stay: a person keeps some of their own there (Omni's hardware keymaps).
#
# A plain `cp -r` puts a folder inside a destination that is there already. So from the second switch on nothing arrived:
# shared/unexpected_keyboard kept the layouts of its first, and each new one went to
# shared/unexpected_keyboard/unexpected_keyboard. What that left is taken away here, file by file, where the source has
# the same file; anything else in it is left and named.
copy_to_shared_dir() {
  local src=$1 dest=$2 name inner file
  if [ -n "${DRY_RUN:-}" ]; then echo "Would copy $src to $dest"; return 0; fi
  if [ -e "$dest" ] && { { [ -d "$src" ] && [ ! -d "$dest" ]; } || { [ ! -d "$src" ] && [ -d "$dest" ]; }; }; then
    echo "Not copied: of $src and $dest one is a folder and the other a file" >&2
    return 0
  fi
  echo "Copying $src to $dest"
  mkdir -p "$(dirname "$dest")"
  cp -LrT "$src" "$dest"

  name=$(basename "$src")
  inner="$dest/$name"
  if [ ! -d "$src" ] || [ ! -d "$inner" ] || [ -e "$src/$name" ]; then return 0; fi
  while IFS= read -r -d '' file; do
    if [ -e "$src/${file#"$inner"/}" ]; then rm -f "$file"; fi
  done < <(find "$inner" -type f -print0)
  find "$inner" -depth -type d -empty -delete
  if [ -e "$inner" ]; then echo "Left in $inner: files that $src does not have" >&2; fi
}

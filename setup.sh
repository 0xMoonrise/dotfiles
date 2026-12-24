#!/usr/bin/env bash

set -euo pipefail
shopt -s dotglob nullglob

readonly DOTFILES="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
readonly BIN_DIR="${BIN_DIR:-$HOME/.local/bin}"
readonly IGNORE='^(\.|\.\.|\.git|\.gitignore|\.config|\.emacs\.d)$'

log()  { printf '[INFO] %s\n' "$*"; }
warn() { printf '[WARN] %s\n' "$*" >&2; }

link() {
  local src=$1 dst=$2
  mkdir -p "$(dirname "$dst")"
  if [[ -e $dst && ! -L $dst ]]; then
    local bak="$dst.bak.$(date +%Y%m%d%H%M%S)"
    mv -- "$dst" "$bak"
    warn "existing ${dst/#$HOME/\~} moved to ${bak/#$HOME/\~}"
  fi

  ln -sfn -- "$src" "$dst"
  printf '  %s -> %s\n' "${dst/#$HOME/\~}" "${src#"$DOTFILES"/}"
}

link_tree() {
  local dir=$1 file
  [[ -d $DOTFILES/$dir ]] || return 0
  log "Setting up '$dir'"
  while IFS= read -r -d '' file; do
    link "$file" "$HOME/${file#"$DOTFILES"/}"
  done < <(find "$DOTFILES/$dir" -type f -print0)
}

log "Setting up $HOME"
for path in "$DOTFILES"/.*; do
  name=${path##*/}
  [[ $name =~ $IGNORE ]] && continue
  link "$path" "$HOME/$name"
done

link_tree ".config"
link_tree ".emacs.d"

if [[ -d $DOTFILES/utils ]]; then
  log "Installing utils into ${BIN_DIR/#$HOME/\~}"
  for path in "$DOTFILES"/utils/*; do
    [[ -f $path ]] || continue
    [[ -x $path ]] || warn "${path#"$DOTFILES"/} is not executable (chmod +x it)"
    link "$path" "$BIN_DIR/${path##*/}"
  done

  case ":$PATH:" in
    *":$BIN_DIR:"*) ;;
    *) warn "${BIN_DIR/#$HOME/\~} is not in PATH; add to your shell rc:"
       warn "  export PATH=\"\$HOME/.local/bin:\$PATH\"" ;;
  esac
fi

log "Done"

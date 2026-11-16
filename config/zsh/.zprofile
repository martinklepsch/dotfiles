# Login shells: environment and PATH (ported from config.fish + fish_user_paths).

[[ -x /opt/homebrew/bin/brew ]] && eval "$(/opt/homebrew/bin/brew shellenv)"

export LC_ALL=en_US.UTF-8
export LANG=en_US.UTF-8
if [[ $OSTYPE == darwin* ]]; then export EDITOR=zed; else export EDITOR=vim; fi
export COMMAND_MODE=unix2003
export OP_BIOMETRIC_UNLOCK_ENABLED=true
export OBSIDIAN_DIR="$HOME/Obsidian/Personal"
export GOPATH="$HOME/code/08-go"

[[ -f "$HOME/.cargo/env" ]] && source "$HOME/.cargo/env"

# Keep PATH entries unique; first entry wins.
typeset -U path

# Directories added with `paththis` (one per line), newest first.
local_paths=()
[[ -f "$ZDOTDIR/paths.local" ]] && local_paths=("${(@f)$(<"$ZDOTDIR/paths.local")}")

path=(
  $local_paths
  $HOME/.bin
  $HOME/.local/bin
  $HOME/.bun/bin
  $HOME/.exo/bin
  $GOPATH/bin
  $HOME/code/02-oss/Fennel
  $HOME/code/03-personal/tlog/_build
  /opt/homebrew/opt/postgresql@16/bin
  /opt/homebrew/opt/ruby/bin
  /usr/local/bin
  /usr/local/sbin
  $path
  $HOME/.orbstack/bin
  /Applications/Ghostty.app/Contents/MacOS
)
unset local_paths

# Drop directories that don't exist.
path=(${^path}(N-/))
export PATH

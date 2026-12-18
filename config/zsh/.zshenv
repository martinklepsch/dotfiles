# Read by every zsh (interactive or not, login or not). Keep it small.
# ~/.zshenv sets ZDOTDIR to this directory and sources this file.

export XDG_CONFIG_HOME="$HOME/.config"
export ZDOTDIR="$XDG_CONFIG_HOME/zsh"
[[ -f "$HOME/.cargo/env" ]] && . "$HOME/.cargo/env"

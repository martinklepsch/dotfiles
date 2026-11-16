# Custom key bindings ported from fish.

# Ctrl+G: fuzzy-jump to a ghq repository (was decors/fish-ghq).
# Like the fish plugin, the current command line is used as the fzf query.
ghq-cd-widget() {
  local dir
  dir=$(ghq list --full-path | fzf ${=GHQ_SELECTOR_OPTS} --query="$BUFFER")
  if [[ -n $dir ]]; then
    cd -- "$dir"
    _prompt_git_update
  fi
  zle reset-prompt
}
zle -N ghq-cd-widget
bindkey '^G' ghq-cd-widget

# Ctrl+B: fuzzy-pick a branch and check it out.
interactive-checkout-widget() {
  zle -I
  interactive-checkout
  _prompt_git_update
  zle reset-prompt
}
zle -N interactive-checkout-widget
bindkey '^B' interactive-checkout-widget

# Alt+Left/Right: word jumps (fish default).
bindkey '^[[1;3D' backward-word
bindkey '^[[1;3C' forward-word
bindkey '^[b' backward-word
bindkey '^[f' forward-word

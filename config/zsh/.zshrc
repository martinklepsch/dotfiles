# Interactive shells. Environment and PATH live in .zprofile.

# --- Options ---------------------------------------------------------------
setopt auto_cd               # type a directory name to cd into it (like fish)
setopt auto_pushd pushd_ignore_dups pushd_silent
setopt interactive_comments  # allow # comments at the prompt
setopt no_beep
WORDCHARS=${WORDCHARS//[\/.-]/}   # Alt+Backspace stops at / . - like fish

# --- History (fish-like: big, shared live between sessions) ----------------
HISTFILE="$ZDOTDIR/.zsh_history"
HISTSIZE=200000
SAVEHIST=200000
setopt share_history extended_history
setopt hist_ignore_all_dups hist_ignore_space hist_reduce_blanks hist_verify

# --- Completion ------------------------------------------------------------
fpath=(
  $ZDOTDIR/completions
  /opt/homebrew/share/zsh/site-functions
  /Applications/OrbStack.app/Contents/Resources/completions/zsh(N-/)
  $fpath
)
autoload -Uz compinit
compinit -d "$ZDOTDIR/.zcompdump"
zstyle ':completion:*' menu select
zstyle ':completion:*' matcher-list 'm:{a-zA-Z}={A-Za-z}' 'r:|[._-]=* r:|=*'
zstyle ':completion:*' list-colors "${(s.:.)LS_COLORS}"
zstyle ':completion:*:descriptions' format '%F{yellow}-- %d --%f'
zstyle ':completion:*' group-name ''

# --- Functions (one file per function, like fish's functions/) -------------
fpath=($ZDOTDIR/functions $fpath)
autoload -Uz $ZDOTDIR/functions/*(N:t)

source "$ZDOTDIR/aliases.zsh"
source "$ZDOTDIR/prompt.zsh"

# --- Hooks: CMD_DURATION + notify-me (fish_postexec) -----------------------
zmodload zsh/datetime
autoload -Uz add-zsh-hook

_cmd_preexec() {
  _cmd_start=$EPOCHREALTIME
  _cmd_line=$1
}

_cmd_precmd() {
  local exit_status=$?
  [[ -z $_cmd_start ]] && return
  typeset -gi CMD_DURATION=$(( (EPOCHREALTIME - _cmd_start) * 1000 ))
  notify-me "$_cmd_line" $exit_status $CMD_DURATION
  unset _cmd_start _cmd_line
}

add-zsh-hook preexec _cmd_preexec
# Must run before other precmd hooks so it sees the command's exit status.
precmd_functions=(_cmd_precmd ${precmd_functions:#_cmd_precmd})

# --- Key bindings ----------------------------------------------------------
bindkey -e
source "$ZDOTDIR/keys.zsh"

# --- Tools -----------------------------------------------------------------
(( $+commands[direnv] )) && eval "$(direnv hook zsh)"
(( $+commands[fzf] )) && source <(fzf --zsh)   # Ctrl+R history, Ctrl+T files, Alt+C dirs

[[ $OSTYPE == darwin* ]] && personal-services

# --- Plugins (order matters: syntax highlighting before substring search) --
# Homebrew on macOS; apt (/usr/share) or a git clone (~/.local/share) on Linux.
for _plugin in zsh-autosuggestions zsh-syntax-highlighting zsh-history-substring-search; do
  for _dir in /opt/homebrew/share /usr/share $HOME/.local/share; do
    [[ -r $_dir/$_plugin/$_plugin.zsh ]] && { source $_dir/$_plugin/$_plugin.zsh; break }
  done
done
unset _plugin _dir

ZSH_AUTOSUGGEST_STRATEGY=(history completion)
HISTORY_SUBSTRING_SEARCH_PREFIXED=1                 # match from the start, like fish
HISTORY_SUBSTRING_SEARCH_ENSURE_UNIQUE=1
HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_FOUND='bold'
HISTORY_SUBSTRING_SEARCH_HIGHLIGHT_NOT_FOUND=''
bindkey '^[[A' history-substring-search-up
bindkey '^[[B' history-substring-search-down
bindkey '^P' history-substring-search-up
bindkey '^N' history-substring-search-down

# Port of the fish_prompt in config.fish:
#   <path in red> (<branch in blue><+ahead-behind>|<→staged⚡dirty✖conflicted or ✔><⚑stash>)
# Path is relative to the git root inside a repo (empty at the root),
# otherwise fish's prompt_pwd style (~/c/g/k/k3i-intern).

setopt prompt_subst

# fish prompt_pwd: abbreviate every component but the last to one character.
_prompt_pwd() {
  local p=${PWD/#$HOME/\~}
  [[ $p == '~' || $p == / ]] && { print -r -- $p; return }
  local -a parts=("${(@s:/:)p}")
  local i out=""
  for (( i = 1; i < $#parts; i++ )); do
    if [[ -z ${parts[i]} ]]; then
      continue
    elif [[ ${parts[i]} == .* ]]; then
      out+="${parts[i][1,2]}/"
    else
      out+="${parts[i][1]}/"
    fi
  done
  [[ $p == /* ]] && out="/$out"
  print -r -- "$out${parts[-1]}"
}

# Sets _prompt_git_root and _prompt_git (the " (...)" segment) in one pass.
_prompt_git_update() {
  _prompt_git_root="" _prompt_git=""
  local rp
  rp=$(git rev-parse --show-toplevel --git-common-dir 2>/dev/null) || return
  local -a lines=("${(@f)rp}")
  _prompt_git_root=${lines[1]}
  local common=${lines[2]}
  [[ $common != /* ]] && common="$PWD/$common"

  local out line head oid xy
  local -a ab
  local -i ahead=0 behind=0 staged=0 dirty=0 conflicted=0 stash=0
  out=$(git status --porcelain=v2 --branch --untracked-files=no 2>/dev/null) || return
  for line in "${(@f)out}"; do
    case $line in
      '# branch.head '*) head=${line#\# branch.head } ;;
      '# branch.oid '*)  oid=${line#\# branch.oid } ;;
      '# branch.ab '*)
        ab=(${=${line#\# branch.ab }})
        ahead=${ab[1]#+}
        behind=${ab[2]#-}
        ;;
      'u '*) (( conflicted++ )) ;;
      [12]' '*)
        xy=${line[3,4]}
        [[ ${xy[1]} != . ]] && (( staged++ ))
        [[ ${xy[2]} != . ]] && (( dirty++ ))
        ;;
    esac
  done
  [[ -f $common/logs/refs/stash ]] && stash=${#${(@f)"$(<$common/logs/refs/stash)"}}

  [[ $head == '(detached)' ]] && head="(${oid[1,8]})"

  local upstream=""
  (( ahead )) && upstream+="+$ahead"
  (( behind )) && upstream+="-$behind"

  local info=""
  (( conflicted )) && info+="✖$conflicted"
  (( staged )) && info+="→$staged"
  (( dirty )) && info+="⚡$dirty"
  (( stash )) && info+="⚑$stash"
  [[ -z $info ]] && info="✔"   # fish only shows ✔ when there is nothing else

  _prompt_git=" (%F{blue}${head//\%/%%}%f$upstream|$info)"
}

_prompt_path() {
  local p
  if [[ -n $_prompt_git_root ]]; then
    p=${PWD#$_prompt_git_root}
    p=${p#/}
  else
    p=$(_prompt_pwd)
  fi
  # Escape % so prompt expansion leaves the path alone.
  print -r -- "${p//\%/%%}"
}

autoload -Uz add-zsh-hook
add-zsh-hook precmd _prompt_git_update

PROMPT='%F{red}$(_prompt_path)%f$_prompt_git '

# Aliases ported from config.fish.

alias c='clear'
alias hl='less -R'
alias lg='lazygit'
alias og='ogpk -p'
alias d='sudo docker'
alias ia='open -a "iA Writer"'
alias pn='pnpm'
alias op-signin='export OP_SESSION_my=$(op signin my --raw)'
alias cdicloud='cd ~/Library/Mobile\ Documents/com~apple~CloudDocs/'
alias cd-obsidian='cd $OBSIDIAN_DIR'

# macOS helpers
alias hide-desktop='defaults write com.apple.finder CreateDesktop false; killall Finder'
alias show-desktop='defaults write com.apple.finder CreateDesktop true; killall Finder'
alias show-hidden='defaults write com.apple.finder AppleShowAllFiles YES; killall Finder'
alias hide-hidden='defaults write com.apple.finder AppleShowAllFiles NO; killall Finder'
alias better-dns='sudo networksetup -setdnsservers Wi-Fi 8.8.8.8 8.8.4.4 208.67.222.222 208.67.220.220'
alias awdl='sudo ifconfig awdl0'
alias sprunge="curl -F 'sprunge=<-' http://sprunge.us"

alias g='git'
alias view-pr='gh pr view --web'

alias ec='pushd ~/etc; git ls-files | fzf | xargs $EDITOR; popd'
alias ef='$EDITOR ~/.config/fish/config.fish'
alias ez='$EDITOR $ZDOTDIR'
alias eg='$EDITOR ~/.gitconfig'
alias et='$EDITOR ~/.tmux.conf'
alias ev='$EDITOR ~/.config/nvim/init.lua'
alias ee='$EDITOR ~/.emacs.d/init.el'
alias eo='$EDITOR ~/Dropbox/org/testing.org'
alias be='bundle exec'

alias tma='tmux attach -t'
alias tml='tmux list-sessions'
alias tmn='tmux new -s'
alias tmn.='tmux new -s $(basename $PWD)'

alias j7='export JAVA_HOME=$(/usr/libexec/java_home -v 1.7.0_80)'
alias j8='export JAVA_HOME=$(/usr/libexec/java_home -v 1.8.0_181)'
alias j9='export JAVA_HOME=$(/usr/libexec/java_home -v 9.0.1)'
alias j10='export JAVA_HOME=$(/usr/libexec/java_home -v 10.0.1)'
alias j11='export JAVA_HOME=$(/usr/libexec/java_home -v 11.0.6)'

alias ...='cd ../..'
alias ....='cd ../../..'
alias .....='cd ../../../..'

alias md='mkdir -p'

alias l1='tree --du --dirsfirst -ChFL 1'
alias l2='tree --du --dirsfirst -ChFL 2'
alias l3='tree --gitignore --dirsfirst -ChFL 3'
alias ll1='tree --du --dirsfirst -ChFupDaL 1'
alias ll2='tree --du --dirsfirst -ChFupDaL 2'
alias ll3='tree --du --dirsfirst -ChFupDaL 3'
alias l='l1'
alias ll='ll1'

alias lua='rlwrap lua'
alias fennel='rlwrap fennel'

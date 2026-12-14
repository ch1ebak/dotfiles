#     ____   ___    _____  __  __  #
#    / __ ) /   |  / ___/ / / / /  #
#   / __  |/ /| |  \__ \ / /_/ /   #
#  / /_/ // ___ | ___/ // __  /    #
# /_____//_/  |_|/____//_/ /_/     #


# OPTIONS
## Exports
export TERM="ghostty"
export EDITOR="emacs"
export FZF_DEFAULT_COMMAND='find . \! \( -type d -path ./.git -prune \) \! -type d \! -name '\''*.tags'\'' -printf '\''%P\n'\'
export PATH="$HOME/Projekty/scripts:$HOME/.local/hin:$PATH"
export MANPAGER='nvim +Man!'

## Options
bind "set colored-stats on"
bind "set colored-completion-prefix on"
bind "set completion-ignore-case on"
bind "set completion-map-case on"
bind "set show-all-if-ambiguous on"
bind "set mark-symlinked-directories on"
complete -cf sudo

## Keybindings
set -o vi
bind Space:magic-space
bind '"\e[A": history-search-backward'
bind '"\e[B": history-search-forward'

## Shopt
shopt -s autocd
shopt -s cdspell
shopt -s histappend
shopt -s cmdhist

## History
export PROMPT_COMMAND="history -a"
export HISTSIZE=2000
export HISTFILESIZE=2000
export HISTCONTROL=erasedups:ignoredups:ignorespace

## Prompt
PS1="\[\033[31m\]\w >\[\e[m\] "


# ALIASES
## Nix
alias nsp="nix-shell -p"
alias nurse="sudo nixos-rebuild switch --flake ~/.nixos-btw#nixos-btw"
alias ffs="sudo nix flake update --flake ~/.nixos-btw; sudo nixos-rebuild switch --flake ~/.nixos-btw#nixos-btw"
alias nedit="cd ~/.nixos-btw; nvim configuration.nix"

## Commands
### cd
alias ..="cd .."
alias cd.="cd .."
alias cd..="cd ../.."
alias cd...="cd ../../.."
alias cd....="cd ../../../.."

### other
alias bt="btop"
alias cal="cal -3 -m --color=auto"
alias cp="cp -i"
alias df="df -hl --exclude-type=tmpfs --exclude-type=devtmpfs --exclude-type=efivarfs"
alias fd="fd -Hia --color always"
alias gc="git clone"
alias ls="ls -AGFhlv --color=always --group-directories-first"
alias mkd="mkdir -pv"
alias mv="mv -i"
alias rg="rg -i --unrestricted --follow --pretty"
alias stow="stow ."
alias stowa="stow . --adopt"
alias xbl="brightnessctl --device=intel_backlight set "
alias yt-dlp="yt-dlp -f bestvideo[height=1080][ext=mp4]+bestaudio[ext=m4a]/best[ext=mp4]/best"

alias em="emacs -nw"
alias n="nvim"
alias n.="nvim ."
alias y="yazi"

# Fashfetch
fastfetch

# FZF
eval "$(fzf --bash)"

# Zoxide
eval "$(zoxide init bash)"

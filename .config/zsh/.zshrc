# Enable Powerlevel10k instant prompt. Should stay close to the top of ~/.config/zsh/.zshrc.
# Initialization code that may require console input (password prompts, [y/n]
# confirmations, etc.) must go above this block; everything else may go below.
if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
  source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
fi

#P10k
source ~/.local/share/powerlevel10k/powerlevel10k.zsh-theme

# EXPORTS
export TERM="ghostty"
export EDITOR="nvim"
export FZF_DEFAULT_COMMAND='find . \! \( -type d -path ./.git -prune \) \! -type d \! -name '\''*.tags'\'' -printf '\''%P\n'\'
export PATH="$HOME/Projekty/scripts:$HOME/.local/bin:$PATH"
export MANPAGER='nvim +Man!'

# COMPLETIONS
autoload -Uz compinit && compinit
zstyle ':completion:*' matcher-list 'm:{a-z}={A-Za-z}'
zstyle ':completion:*' list-colors "${(s.:.)LS_COLORS}"
zstyle ':completion:*' menu no
zstyle ':fzf-tab:complete:cd:*' fzf-preview 'ls --color $realpath'
zstyle ':fzf-tab:complete:__zoxide_z:*' fzf-preview 'ls --color $realpath'

# HISTORY
HISTSIZE=5000
HISTFILE=~/.config/zsh/zsh_history
SAVEHIST=$HISTSIZE
HISTDUP=erase
setopt appendhistory
setopt sharehistory
setopt hist_ignore_space
setopt hist_ignore_all_dups
setopt hist_save_no_dups
setopt hist_ignore_dups
setopt hist_find_no_dups

# KEYMAPS
bindkey -e
bindkey '^k' history-search-backward
bindkey '^j' history-search-forward
bindkey '^[w' kill-region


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
alias df="duf -only local"
alias fd="fd -Hia --color always"
alias ff="fastfetch"
alias gc="git clone"
alias ls="lsd -AGFhlv --color=always --group-directories-first"
alias mkd="mkdir -pv"
alias mv="mv -i"
alias rg="rg -i --unrestricted --follow --pretty"
alias stow="stow ."
alias stowa="stow . --adopt"
alias xbl="brightnessctl --device=intel_backlight set "
alias yt-dlp="yt-dlp -f bestvideo[height=1080][ext=mp4]+bestaudio[ext=m4a]/best[ext=mp4]/best"
alias elm="eilmeldung"
alias n="nvim"
alias n.="nvim ."
alias y="yazi"


# Shell integrations
eval "$(zoxide init zsh)"
source <(fzf --zsh)
[[ ! -f ~/.config/zsh/.p10k.zsh ]] || source ~/.config/zsh/.p10k.zsh

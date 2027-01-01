# Modified from "Sensible, short .zshrc"
# Gist page: git.io/vSBRk
# Raw file:  curl -L git.io/sensible-zshrc

# Keep the existing history file and share entries across sessions.
HISTFILE=~/.history-zsh
HISTSIZE=10000
SAVEHIST=10000
setopt append_history bang_hist extended_history share_history
setopt hist_expire_dups_first hist_find_no_dups hist_ignore_dups
setopt hist_ignore_space hist_reduce_blanks hist_verify

setopt interactive_comments
unsetopt correct_all
export BLOCK_SIZE="'1"

# Deduplicate inherited entries and exclude the current directory.
typeset -U path
path=("${(@)path:#.}")
path=("${(@)path:#}")

# BINDKEY
bindkey -e
bindkey '\e[3~' delete-char
bindkey '^p' history-search-backward
bindkey '^n' history-search-forward
bindkey ' '  magic-space

# Stow deploys the three shared modules as individual symlinks.
for _module in aliases completion prompt; do
    if [[ -r "$HOME/.config/zsh/$_module.zsh" ]]; then
        source "$HOME/.config/zsh/$_module.zsh"
    else
        print -u2 "Missing Zsh module: $_module.zsh (check GNU Stow)"
    fi
done
unset _module

# Optional platform and machine overrides, in that order.
case $OSTYPE in
    darwin*) _platform=macos ;;
    linux*)  _platform=linux ;;
    *)       _platform= ;;
esac
if [[ -n $_platform && -r "$HOME/.config/zsh/$_platform.zsh" ]]; then
    source "$HOME/.config/zsh/$_platform.zsh"
fi
unset _platform

if [[ -r "$HOME/.config/zsh/local.zsh" ]]; then
    source "$HOME/.config/zsh/local.zsh"
fi

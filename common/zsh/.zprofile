# ~/.zprofile
# Portable login environment

# -------------------------------------------------------------------
# Platform-specific environment
# -------------------------------------------------------------------

case "$OSTYPE" in
    darwin*)
        [[ -r "$HOME/.config/zsh/macos-profile.zsh" ]] &&
            source "$HOME/.config/zsh/macos-profile.zsh"
        ;;
    linux*)
        [[ -r "$HOME/.config/zsh/linux-profile.zsh" ]] &&
            source "$HOME/.config/zsh/linux-profile.zsh"
        ;;
esac

# -------------------------------------------------------------------
# Personal executables
# -------------------------------------------------------------------

typeset -U path

if [[ -d "$HOME/.local/bin" ]]; then
    path+=("$HOME/.local/bin")
fi

export PATH

# -------------------------------------------------------------------
# Machine-local overrides
# -------------------------------------------------------------------

if [[ -r "$HOME/.config/zsh/local-profile.zsh" ]]; then
    source "$HOME/.config/zsh/local-profile.zsh"
fi

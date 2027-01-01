# Show the computer running this shell. An SSH alias can differ from its hostname.
# Optional override in ~/.config/zsh/local-profile.zsh: export PROMPT_MACHINE=euler
unset TK_LAVENDER TK_GREEN TK_AMBER TK_NEUTRAL
_tk_host=${PROMPT_MACHINE:-${HOST%%.*}}
_tk_ssh=''
[[ -n $SSH_CONNECTION || -n $SSH_CLIENT || -n $SSH_TTY ]] && _tk_ssh='⇢ '

case $OSTYPE in
    darwin*) _tk_os='' ;;
    linux*)  _tk_os=''
             [[ -f /etc/arch-release ]] && _tk_os='' ;;
    *)       _tk_os='•' ;;
esac

_tk_label="$_tk_os $_tk_ssh$_tk_host"
case ${(L)_tk_host} in
    tkmba) export TK_LAVENDER="$_tk_label"; _tk_color=147 ;;
    euler) export TK_GREEN="$_tk_label";    _tk_color=114 ;;
    gauss) export TK_AMBER="$_tk_label";    _tk_color=215 ;;
    *)     export TK_NEUTRAL="$_tk_label";  _tk_color=250 ;;
esac

# Starship owns the prompt when its initialization succeeds.
if command -v starship >/dev/null 2>&1 && _starship_init=$(starship init zsh) &&
    [[ -n $_starship_init ]] && eval "$_starship_init"; then
    unset _starship_init
else
    unset _starship_init
    autoload -Uz vcs_info
    zstyle ':vcs_info:*' enable git
    zstyle ':vcs_info:git:*' formats ' %F{cyan}(%b)%f'
    precmd_vcs_info() { vcs_info }
    precmd_functions+=(precmd_vcs_info)
    setopt prompt_subst
    PROMPT="%F{$_tk_color}${_tk_ssh}%m%f "'%B%F{yellow}%~%f%b${vcs_info_msg_0_}%(!.#.>) '
    RPROMPT='%F{magenta}%*%f'
fi
unset _tk_host _tk_color _tk_ssh _tk_os _tk_label

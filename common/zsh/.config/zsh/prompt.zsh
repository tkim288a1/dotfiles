# Starship owns the prompt when its initialization succeeds.
if (( $+commands[starship] )) && _starship_init=$(starship init zsh) &&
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
    PROMPT='%F{cyan}%m%f %B%F{yellow}%~%f%b${vcs_info_msg_0_}%(!.#.>) '
    RPROMPT='%F{magenta}%*%f'
fi

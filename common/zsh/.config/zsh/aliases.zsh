# Prefer GNU ls where available.
if (( $+commands[gls] )); then
    myls='gls --color=auto --group-directories-first -F'
elif [[ $OSTYPE == linux* ]] && command ls --version 2>/dev/null | command grep -q 'GNU coreutils'; then
    myls='ls --color=auto --group-directories-first -F'
else
    export CLICOLOR=1
    myls='ls -GF'
fi

# BASIC ALIASES (LS, HISTORY, CD, ETC)
alias ls="${myls}"
alias ll="${myls} -l"
alias la="${myls} -la"
alias l="${myls} -lah"
alias h="history"
alias hg="history -1000 | grep -i"
alias ,="cd .."
alias m="less"

# GIT
alias gd="git diff"
alias gs="git status 2>/dev/null"
alias gl="git log --oneline --graph"
function gc() { git clone ssh://git@github.com/"$*" }
function gg() { git commit -m "$*" }
unset myls

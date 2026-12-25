#########
# Linux #
#########

function jr_open {
    kde-open5 "${@}"
}

alias gdate="date"
alias dtr="$HOME/server/dango/transmission-remote.sh"
alias tearfree="$HOME/server/orion/scripts/tearfree.zsh"

# Fixup terminfo
if [[ "$TERM_PROGRAM" == "iTerm.app" ]] then
    TERM=iTerm2.app
fi

function ssh {
    if (( $+commands[secret-tool] )) then
        if ! ssh-add -l >/dev/null 2>/dev/null ; then
            # use secret-tool to attempt unlocking the secrets database,
            # which in turn will start the ssh agent
            secret-tool lookup program ssh user dummy
        fi
    fi
    command ssh "${@}"
}

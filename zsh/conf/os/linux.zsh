#########
# Linux #
#########

# Use a simple alias.
# With shell functions, the opened program would close whenever I close the shell where I started it from.
alias o=xdg-open

alias gdate="date"
alias dtr="$HOME/server/dango/transmission-remote.sh"
alias tearfree="$HOME/server/orion/scripts/tearfree.zsh"

# Fixup terminfo
if [[ "$TERM_PROGRAM" == "iTerm.app" ]] then
    TERM=iTerm2.app
fi

function ssh {
    if ! ssh-add -l >/dev/null 2>/dev/null ; then
        # use secret-tool to attempt unlocking the secrets database,
        # which in turn will start the ssh agent
        secret-tool lookup program ssh user dummy
    fi
    command ssh "${@}"
}

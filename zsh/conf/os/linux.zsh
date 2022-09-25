#########
# Linux #
#########

function jr_open {
    setopt local_options no_monitor
    # ignore some specific warnings but keep showing others
    nohup xdg-open "${@}" 2>&1 \
        | grep -vF 'kf.service.services: KApplicationTrader: mimeType "x-scheme-handler/file" not found' \
        | grep -vF 'kf.kio.core: The recently-used.xbel is not an XBEL file, overwriting.' \
        &
        # end
    # could 'disown' to detach the process from the shell; but I'd like to see the output
}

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

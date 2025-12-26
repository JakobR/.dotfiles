###########
# FreeBSD #
###########

# Show full command name in top by default (-a)
export TOP='-a'

# Add the capability to "clear the screen" after exiting vi, more/less, etc.
export TERMCAP='xterm-256color-clear:te=\E[?1049l:ti=\E[?1049h:tc=xterm-256color'

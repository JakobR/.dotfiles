# The point of this is to have support for the option "--relative-to".
if (( $+commands[grealpath] )) then
    function jr_realpath {
        grealpath "${@}"
    }
else
    function jr_realpath {
        realpath "${@}"
    }
fi

# Print current directory relative to home folder.
function rpwd {
    jr_realpath --relative-to="$HOME" "$(pwd -r)"
}

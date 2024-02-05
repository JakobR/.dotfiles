## Link cargo build folders ("target") into $HOME/.cache/build/

# Find the cargo root directory.
# This is the topmost directory that contains a "Cargo.toml" file.
function find_cargo_root {
    local dir="${1:-$PWD}"
    dir="${dir:P}"  # get realpath of directory
    # Find the project root by going up recursively
    local rootdir="/"
    while [[ "$dir" != "/" ]] do
        if [[ -f "${dir}/Cargo.toml" ]] then
            rootdir="$dir"
        fi
        dir="${dir:h}"
    done
    printf "%s\n" "$rootdir"
}

function ensure_cargo_target_symlink {
    local dir="$(find_cargo_root)"
    if [[ "$dir" = "/" ]] then
        return 0
    fi
    local target="${dir}/target"
    if [[ -e "$target" ]] then
        return 0
    fi
    local reldir="$(jr_realpath --relative-to="$HOME" "$dir")"
    local name="cargo-${reldir//\//%}"  # replace every '/' by '%'
    local build_dir="$HOME/.cache/build/$name"
    echo "Linking cargo target: $target -> $build_dir"
    mkdir -p "$build_dir"
    ln -s "$build_dir" "$target"
}

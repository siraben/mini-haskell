compile() {
    echo "$1 + $2 -> $3"
    # EOF declines the VM's interactive prompt.
    build/blynn "$1" "$2" "$3" </dev/null >/dev/null
    # Classy can report a compiler error on its output channel and exit 0.
    if [ "$(tail -c 1 "$3")" != ';' ]; then
        echo "Invalid compiler output in $3" >&2
        head -c 200 "$3" >&2
        echo >&2
        exit 1
    fi
}

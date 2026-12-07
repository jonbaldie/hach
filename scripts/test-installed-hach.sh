#!/usr/bin/env bash
set -euo pipefail

on_path=false
if [[ ${1:-} == --on-path ]]; then
    on_path=true
    shift
fi
if [[ $# -ne 1 || ! -f $1 || ! -x $1 ]]; then
    printf 'Usage: %s [--on-path] /path/to/built/hach\n' "$0" >&2
    exit 2
fi

checkout=$(cd "$(dirname "$0")/.." && pwd -P)
revision=$(git -C "$checkout" rev-parse HEAD)
if [[ -n $(git -C "$checkout" status --porcelain) ]]; then
    revision+=-dirty
fi
artifact=$(cd "$(dirname "$1")" && printf '%s/%s' "$(pwd -P)" "$(basename "$1")")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
work=$(cd "$work" && pwd -P)
mkdir "$work/home" "$work/session"
smoke_path=$PATH
expected_path=''
if ! "$on_path"; then
    mkdir "$work/bin"
    expected_path=$work/bin/hach
    cp "$artifact" "$expected_path"
    chmod +x "$expected_path"
    smoke_path="$work/bin:/usr/bin:/bin"
fi
cd "$work/session"

# Use a fresh shell outside the checkout for either PATH install.
env -i HOME="$work/home" PATH="$smoke_path" GHCRTS=-N2 \
    /bin/bash --noprofile --norc -euo pipefail -c '
        resolved=$(command -v hach)
        [[ -z $1 || $resolved == "$1" ]]
        cmp "$2" "$resolved"
        version=$(hach --version)
        [[ $version == "hach "* ]]
        output=$(hach --exec "printf %s hach-installed-smoke")
        test "$output" = hach-installed-smoke
        printf "PASS revision=%s platform=%s path=%s version=%s exec=%s\n" "$3" "$(uname -sm)" "$resolved" "$version" "$output"
    ' smoke "$expected_path" "$artifact" "$revision"

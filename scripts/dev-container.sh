#!/usr/bin/env bash
set -euo pipefail

checkout=$(git rev-parse --show-toplevel)
tty=-i
if [[ -t 0 && -t 1 ]]; then
    tty=-it
fi
exec docker run --cpus=2 --memory=2g "$tty" --rm -v "$checkout:/workspace" hach:dev "$@"

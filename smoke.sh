#!/bin/bash
set -euo pipefail
image=$1
shift
docker run --rm --cpus=2 --memory=2g --network none "$@" "$image" bash -ec '
    test "$PWD" = /workspace
    test "$(ghc --numeric-version)" = 9.12.1
    test "$(cabal --numeric-version)" = 3.18.1.0
    ghc-pkg latest base
    for tool in git gh rg python3 curl sudo; do command -v "$tool"; done
    exe=$(cabal list-bin --offline exe:hach)
    integration=$(cabal list-bin --offline exe:hach-integration-test)
    suite=$(cabal list-bin --offline test:hach-test)
    test -x "$exe" && test -x "$integration" && test -x "$suite" || exit 1
    GHCRTS=-N2 "$exe" --version
    GHCRTS=-N2 "$exe" --exec "test -f hach.cabal && test -f README.md && echo workspace-ok"
    cabal build --offline all -j2
    HACH_CI_SPECS="Hach.CoreSpec Hach.CLISpec" "$suite"
'

#!/bin/bash
# Cleanup owner for this pass: run on completion or early exit. Idempotent.
E=$EVIDENCE
W=$(cat $E/workspace.path 2>/dev/null)
tmux -L hach-et-iterm kill-server 2>/dev/null
for f in $E/iterm.window $E/iterm2.window; do [ -f $f ] && osascript -e "tell application \"iTerm2\" to close (first window whose id is $(cat $f))" 2>/dev/null; done
[ -f $E/session.dirs ] && while read -r d; do [ -n "$d" ] && rm -rf "$HOME/.hach/sessions/$d"; done < $E/session.dirs
[ -n "$W" ] && [ -d "$W" ] && rm -rf "$W"
echo "teardown done"

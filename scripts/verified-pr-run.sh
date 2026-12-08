#!/usr/bin/env bash
# Keep the existing workflow entrypoint for post-merge reuse.
exec python3 "$(dirname "$0")/verified_pr_run.py" "$@"

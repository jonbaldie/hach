#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 1 || ! -f "$1" ]]; then
  echo "Usage: bash scripts/test-chatgpt-plan.sh /path/to/staged-linux-hach" >&2
  exit 2
fi

binary=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
scripts=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
image=hach-chatgpt-plan-fixture
docker build --tag "$image" "$scripts/chatgpt-plan"
docker run --rm --init --network none --dns 127.0.0.1 --cpus=2 --memory=2g \
  --read-only --security-opt no-new-privileges \
  --cap-drop ALL --cap-add CHOWN --cap-add DAC_OVERRIDE \
  --cap-add SETUID --cap-add SETGID --cap-add NET_BIND_SERVICE \
  --add-host auth.openai.com:127.0.0.1 \
  --add-host api.openai.com:127.0.0.1 \
  --add-host openrouter.ai:127.0.0.1 \
  --tmpfs /tmp:rw,nosuid,nodev,exec,mode=1777 \
  --tmpfs /etc/ssl/certs:rw,nosuid,nodev,mode=0755 \
  --tmpfs /home/hach-fixture:rw,nosuid,nodev,mode=0700,uid=10001,gid=10001 \
  --mount "type=bind,source=$binary,target=/input/hach,readonly" \
  "$image"

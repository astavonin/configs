#!/usr/bin/env bash
# An application that asks for extended keys must receive Shift+Enter as
# something other than a plain Enter, or it cannot insert a newline with it.
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
tmp="$(mktemp -d)"
sock="keytest-$$"
trap 'tmux -L "$sock" kill-server 2>/dev/null || true; rm -rf "$tmp"' EXIT

# Only the key option is loaded: the full config would start plugins and restore sessions.
grep -E '^set .* extended-keys ' "$repo/tmux/.tmux.conf" > "$tmp/keys.conf" || true

tmux -L "$sock" -f /dev/null new-session -d
tmux -L "$sock" source-file "$tmp/keys.conf"
# Request modifyOtherKeys, then dump whatever the next key press delivers.
tmux -L "$sock" new-window "stty raw -echo; printf '\033[>4;2m'; dd bs=32 count=1 2>/dev/null | od -An -c > '$tmp/out'"
sleep 1
tmux -L "$sock" send-keys S-Enter
sleep 1

got="$(tr -d ' \n' < "$tmp/out")"
if [[ "$got" == '\r' || -z "$got" ]]; then
    echo "FAIL: Shift+Enter arrived as '$got'"
    exit 1
fi
echo "ok: Shift+Enter arrived as $got"

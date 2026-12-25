#!/usr/bin/env bash
# The resurrect save hook needs GNU sed: BSD sed reads "-E" as a backup suffix.
# So it must be set on Linux and left unset elsewhere.
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
tmp="$(mktemp -d)"
sock="hooktest-$$"
trap 'tmux -L "$sock" kill-server 2>/dev/null || true; rm -rf "$tmp"' EXIT

# Only the hook line is loaded: the full config would start plugins and restore sessions.
grep '@resurrect-hook-post-save-layout' "$repo/tmux/.tmux.conf" > "$tmp/hook.conf"
mkdir "$tmp/bin"

fail=0
for os in Linux Darwin; do
    printf '#!/bin/sh\necho %s\n' "$os" > "$tmp/bin/uname"
    chmod +x "$tmp/bin/uname"
    PATH="$tmp/bin:$PATH" tmux -L "$sock" -f /dev/null new-session -d
    tmux -L "$sock" source-file "$tmp/hook.conf"
    sleep 1
    got="$(tmux -L "$sock" show-options -gqv @resurrect-hook-post-save-layout)"
    tmux -L "$sock" kill-server
    sleep 1

    want=unset
    [[ "$os" == Linux ]] && want=set
    state=unset
    [[ -n "$got" ]] && state=set
    if [[ "$state" == "$want" ]]; then
        echo "ok: $os hook $state"
    else
        echo "FAIL: $os hook $state, want $want"
        fail=1
    fi
    if [[ "$os" == Linux && -n "$got" && "$got" != *'s#/snap/nvim/[^/ ]+/usr/bin/nvim#nvim#g'* ]]; then
        echo "FAIL: hook text mangled: $got"
        fail=1
    fi
done
exit "$fail"

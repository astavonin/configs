#!/usr/bin/env bash
# A saved snap revision path must still restore after snap removes that revision.
set -euo pipefail

if [[ "$(uname -s)" != Linux ]]; then
    echo "SKIP: snap paths and the save hook are Linux-only"
    exit 0
fi

conf="$(cd "$(dirname "$0")/.." && pwd)/.tmux.conf"
plugin="${RESURRECT_DIR:-$HOME/.tmux/plugins/tmux-resurrect}"
work="$(mktemp -d)"
sock="resurrect-test-$$"
trap 'tmux -L "$sock" kill-server 2>/dev/null || true; rm -rf "$work"' EXIT

old=/snap/nvim/1/usr/bin/nvim
printf 'pane\t0\t:%s\n' "$old" > "$work/save.txt"

# Take only the hook line, so no plugin runs against the live sessions.
grep '^[^#]*@resurrect-hook-post-save-layout ' "$conf" > "$work/hook.conf" || true
tmux -L "$sock" -f /dev/null new-session -d
tmux -L "$sock" source-file "$work/hook.conf"
hook="$(tmux -L "$sock" show-option -gqv @resurrect-hook-post-save-layout)"
if [[ -n "$hook" ]]; then eval "$hook $work/save.txt"; fi

saved="$(cut -f3 "$work/save.txt")"
restored="$("$plugin/strategies/nvim_session.sh" "${saved#:}" "$work")"
if [[ "$restored" != nvim ]]; then
    echo "FAIL: restore would run '$restored', expected 'nvim'" >&2
    exit 1
fi
echo PASS

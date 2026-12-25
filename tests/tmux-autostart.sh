#!/usr/bin/env bash
# Starting tmux from .zshrc must load the config once. Every extra server start
# launches another background restore, and they all pile into the live server.
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
tmp="$(mktemp -d)"
sock="starttest-$$"
real="$(command -v tmux)"
trap '"$real" -L "$sock" kill-server 2>/dev/null || true; rm -rf "$tmp"' EXIT

# Stands in for tpm: a background job that outlives the server that launched it.
echo "run-shell '(sleep 1; $real -L $sock set -ga @hits x) >/dev/null 2>&1 &'" > "$tmp/conf"
mkdir -p "$tmp/bin" "$tmp/.local/share/tmux/resurrect"
touch "$tmp/.local/share/tmux/resurrect/last"
printf '#!/bin/sh\nexec %s -L %s -f %s "$@"\n' "$real" "$sock" "$tmp/conf" > "$tmp/bin/tmux"
chmod +x "$tmp/bin/tmux"

awk '/^# Auto-start tmux/{p=1} p{print} p && /^fi$/{exit}' "$repo/zsh/.zshrc" > "$tmp/block.zsh"
[[ -s "$tmp/block.zsh" ]] || { echo "FAIL: auto-start block not found"; exit 1; }

# No terminal here, so the attach steps fail; only the server starts matter.
env -u TMUX -u TERMINAL_EMULATOR HOME="$tmp" PATH="$tmp/bin:$PATH" zsh -f "$tmp/block.zsh" </dev/null >/dev/null 2>&1 || true
sleep 2

hits="$("$real" -L "$sock" show-options -gqv @hits)"
if [[ "$hits" != x ]]; then
    echo "FAIL: config loaded ${#hits} times, want 1"
    exit 1
fi
echo "ok: config loaded once"

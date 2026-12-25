#!/usr/bin/env bash
# sync.sh must write a public key from the agent for every "IdentityFile *.pub"
# in the SSH configs, or ssh has nothing to select the agent key by.
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/bin" "$tmp/.ssh"

# A work config outside the repo names its own key.
printf 'Host work\n    IdentityFile ~/.ssh/id_work.pub\n' > "$tmp/.ssh/config.work"
names="$(cat "$repo/ssh/config" "$tmp/.ssh/config.work" \
    | awk '$1 == "IdentityFile" && $2 ~ /\.pub$/ { sub(/.*\//, "", $2); sub(/\.pub$/, "", $2); print $2 }' | sort -u)"
{
    echo '#!/bin/sh'
    for n in $names; do echo "echo 'ssh-ed25519 AAAA$n $n'"; done
} > "$tmp/bin/ssh-add"
chmod +x "$tmp/bin/ssh-add"

HOME="$tmp" PATH="$tmp/bin:$PATH" "$repo/sync.sh" --push >/dev/null 2>&1

fail=0
for n in id_ed25519_github id_ed25519_pi id_ed25519_mac id_ed25519_opi6 id_rsa_ubuntu id_rsa_sysdev id_work; do
    if [[ "$(cat "$tmp/.ssh/$n.pub" 2>/dev/null)" == "ssh-ed25519 AAAA$n $n" ]]; then
        echo "ok: $n.pub"
    else
        echo "FAIL: $n.pub not written"
        fail=1
    fi
done
exit "$fail"

#!/usr/bin/env bash
# Without ConnectTimeout, macOS ssh connects by name through Network.framework,
# which failed for every .local host with "Undefined error: 0".
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
fail=0
for host in ubuntu ubuntu-proxy rpi5 mac opi6 sysdev github.com; do
    got="$(ssh -G -F "$repo/ssh/config" "$host" 2>/dev/null | awk '$1 == "connecttimeout" { print $2 }')"
    if [[ "$got" =~ ^[1-9][0-9]*$ ]]; then
        echo "ok: $host timeout $got"
    else
        echo "FAIL: $host has no connect timeout"
        fail=1
    fi
done
exit "$fail"

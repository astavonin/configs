#!/usr/bin/env bash
# sync.sh must keep the Google Drive copies of the untracked local-only files
# current, one way, or later edits to them exist on a single disk.
# The predicates are called through check(), which shellcheck cannot follow.
# shellcheck disable=SC2317,SC2329
set -euo pipefail

repo="$(cd "$(dirname "$0")/.." && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

# A scratch repo, because --pull and bidirectional runs write to the repo side.
mkdir -p "$tmp/repo/ssh" "$tmp/home/.ssh"
cp "$repo/sync.sh" "$tmp/repo/"
printf 'Host example\n' > "$tmp/repo/ssh/config"

home="$tmp/home"
drive="$home/GoogleDrive"
work="$home/.ssh/config.work"
gitlocal="$home/.gitconfig-cartrack-local"
work_bak="$drive/backup/configs-local/ssh-config.work"
git_bak="$drive/backup/configs-local/gitconfig-cartrack-local"

fail=0
check() {
    local name="$1"
    shift
    if "$@"; then
        echo "ok: $name"
    else
        echo "FAIL: $name"
        fail=1
    fi
}
run() { HOME="$home" "$tmp/repo/sync.sh" "$@" 2>&1; }
content_is() { [[ -f "$1" && "$(cat "$1")" == "$2" ]]; }
is_private() { [[ -n "$(find "$1" -perm 600 2>/dev/null)" ]]; }
absent() { [[ ! -e "$1" ]]; }
quiet() { [[ "$1" != *GoogleDrive* ]]; }

(umask 077; echo work-v1 > "$work"; echo git-v1 > "$gitlocal")

out="$(run)"
check "no Drive: Drive folder not created" absent "$drive"
check "no Drive: skipped without output" quiet "$out"

mkdir "$drive"
run --dry-run >/dev/null
check "dry run creates nothing" absent "$drive/backup"

run >/dev/null
check "first run backs up config.work" content_is "$work_bak" work-v1
check "first run backs up gitconfig" content_is "$git_bak" git-v1
check "config.work backup is mode 600" is_private "$work_bak"
check "gitconfig backup is mode 600" is_private "$git_bak"

out="$(run)"
check "unchanged files are not copied again" quiet "$out"

previous="work-v1"
for flag in "" --push --pull; do
    echo "work$flag" > "$work"
    run --dry-run ${flag:+"$flag"} >/dev/null
    check "dry run ${flag:-bidirectional} keeps the old backup" content_is "$work_bak" "$previous"
    run ${flag:+"$flag"} >/dev/null
    check "${flag:-bidirectional} run updates the backup" content_is "$work_bak" "work$flag"
    previous="work$flag"
done
check "updated backup is still mode 600" is_private "$work_bak"

if [[ -f "$work_bak" ]]; then
    echo drive-edit > "$work_bak"
    touch -t 203001010000 "$work_bak"
fi
run >/dev/null
check "newer Drive copy never reaches the system" content_is "$work" work--pull
check "system copy wins over a newer Drive copy" content_is "$work_bak" work--pull

rm "$work" "$gitlocal"
run >/dev/null
check "missing source keeps config.work backup" content_is "$work_bak" work--pull
check "missing source keeps gitconfig backup" content_is "$git_bak" git-v1
check "missing config.work is not restored" absent "$work"
check "missing gitconfig is not restored" absent "$gitlocal"
exit "$fail"

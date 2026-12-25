#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd "$(dirname "$0")" && pwd)"
HOME_DIR="$HOME"

# Mapping: repo_relative_path -> system_absolute_path
declare -a MAPPINGS=(
    "git/.gitconfig:${HOME_DIR}/.gitconfig"
    "git/.gitconfig-cartrack:${HOME_DIR}/.gitconfig-cartrack"
    "git/.gitconfig-github:${HOME_DIR}/.gitconfig-github"
    "nvim/init.vim:${HOME_DIR}/.config/nvim/init.vim"
    "tmux/.tmux.conf:${HOME_DIR}/.tmux.conf"
    "zsh/.zshrc:${HOME_DIR}/.zshrc"
    "c++/.clang-format:${HOME_DIR}/.clang-format"
    "c++/.clang-tidy:${HOME_DIR}/.clang-tidy"
    "rust/.ctags:${HOME_DIR}/.ctags"
    "bat/config:${HOME_DIR}/.config/bat/config"
    "ghostty/config:${HOME_DIR}/.config/ghostty/config"
    # Personal hosts only. Work hosts live in ~/.ssh/config.work, which this
    # config Includes and .gitignore excludes -- the repo is public.
    "ssh/config:${HOME_DIR}/.ssh/config"
)

# Platform-specific mappings. The same repo is synced from both Linux and
# macOS, so these stay out of the list above -- an unconditional entry would
# build a dead ~/Library tree on Linux.
if [[ "$(uname -s)" == "Darwin" ]]; then
    # iTerm2 reads every file in DynamicProfiles/ at startup and on change, so
    # the profile applies without a manual import. That import step is what let
    # the checked-in profile drift from the live one in the first place.
    MAPPINGS+=(
        "iterm2/nord.json:${HOME_DIR}/Library/Application Support/iTerm2/DynamicProfiles/nord.json"
    )
else
    # NetworkManager is Linux-only. Synced against the ~/.config copy, not the
    # installed one: the dispatcher runs scripts out of /etc as root, and this
    # script assumes no sudo. Installing is a separate manual step --
    # see networkmanager/README.md.
    MAPPINGS+=(
        "networkmanager/90-forti-dns-fix:${HOME_DIR}/.config/forti-dns-fix/90-forti-dns-fix"
    )
fi

# Untracked files, because the repo is public: system_path -> Google Drive copy.
DRIVE_DIR="${HOME_DIR}/GoogleDrive"
declare -a DRIVE_BACKUPS=(
    "${HOME_DIR}/.ssh/config.work:${DRIVE_DIR}/backup/configs-local/ssh-config.work"
    "${HOME_DIR}/.gitconfig-cartrack-local:${DRIVE_DIR}/backup/configs-local/gitconfig-cartrack-local"
)

DRY_RUN=false
VERBOSE=false
DIRECTION="" # "", "push", or "pull"

usage() {
    cat <<EOF
Usage: $(basename "$0") [OPTIONS]

Sync config files between this repo and the system.

Options:
    --push       Sync repo -> system only
    --pull       Sync system -> repo only
    -n, --dry-run  Show what would be done without making changes
    -v, --verbose  Show detailed output
    -h, --help     Show this help message

Without --push or --pull, syncs bidirectionally (newer file wins).

Unless --pull is given, also sets up what ssh/config relies on: the 1Password
agent socket link (macOS) and the ~/.ssh/*.pub files the SSH configs name. An existing
~/.ssh/config is backed up to config.bak.<timestamp> before being replaced.

Every run, whatever the direction, also copies the untracked ~/.ssh/config.work
and ~/.gitconfig-cartrack-local to ~/GoogleDrive/backup/configs-local when they
have changed. Nothing is copied back, and without ~/GoogleDrive it is skipped.
EOF
    exit 0
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        --push)    DIRECTION="push"; shift ;;
        --pull)    DIRECTION="pull"; shift ;;
        -n|--dry-run) DRY_RUN=true; shift ;;
        -v|--verbose) VERBOSE=true; shift ;;
        -h|--help) usage ;;
        *) echo "Unknown option: $1"; usage ;;
    esac
done

log() {
    if $VERBOSE; then
        echo "  $*"
    fi
}

# Modification time in epoch seconds, GNU stat or BSD stat.
# Each branch is guarded on producing a number rather than on exit status: GNU
# "stat -f" is filesystem-info, not the BSD time format, so it reads the "%m"
# as a filename, fails, and still prints a filesystem report to stdout. Keying
# off the exit code alone lets that report through as the mtime.
mtime() {
    local out
    if out=$(stat -c %Y "$1" 2>/dev/null) && [[ "$out" =~ ^[0-9]+$ ]]; then
        echo "$out"
        return 0
    fi
    if out=$(stat -f %m "$1" 2>/dev/null) && [[ "$out" =~ ^[0-9]+$ ]]; then
        echo "$out"
        return 0
    fi
    echo "Cannot read modification time: $1" >&2
    return 1
}

# Copy ~/.ssh/config aside when the pending sync would change it.
backup_ssh_config() {
    local repo_file="$1"
    local sys_file="$2"

    [[ "$sys_file" == "${HOME_DIR}/.ssh/config" && -f "$sys_file" ]] || return 0
    # --push also copies identical files; those need no backup.
    if cmp -s "$repo_file" "$sys_file"; then
        return 0
    fi

    local backup
    backup="${sys_file}.bak.$(date +%Y%m%d%H%M%S)"
    echo "-> backup  =>  $backup"
    if ! $DRY_RUN; then
        cp -p "$sys_file" "$backup"
    fi
}

sync_file() {
    local repo_file="$1"
    local sys_file="$2"

    local repo_exists=false
    local sys_exists=false
    [[ -f "$repo_file" ]] && repo_exists=true
    [[ -f "$sys_file" ]] && sys_exists=true

    if ! $repo_exists && ! $sys_exists; then
        log "SKIP (neither exists): $repo_file"
        return
    fi

    # Determine sync direction
    local action="" # "to_sys", "to_repo", or ""
    if [[ "$DIRECTION" == "push" ]]; then
        if $repo_exists; then
            action="to_sys"
        else
            log "SKIP (not in repo): $repo_file"
            return
        fi
    elif [[ "$DIRECTION" == "pull" ]]; then
        if $sys_exists; then
            action="to_repo"
        else
            log "SKIP (not on system): $sys_file"
            return
        fi
    else
        # Bidirectional: newer wins
        if $repo_exists && ! $sys_exists; then
            action="to_sys"
        elif ! $repo_exists && $sys_exists; then
            action="to_repo"
        elif $repo_exists && $sys_exists; then
            if diff -q "$repo_file" "$sys_file" > /dev/null 2>&1; then
                log "OK (in sync): $repo_file"
                return
            fi
            local repo_mtime sys_mtime
            repo_mtime=$(mtime "$repo_file")
            sys_mtime=$(mtime "$sys_file")
            if [[ "$repo_mtime" -ge "$sys_mtime" ]]; then
                action="to_sys"
            else
                action="to_repo"
            fi
        fi
    fi

    local repo_rel="${repo_file#"$REPO_DIR"/}"
    if [[ "$action" == "to_sys" ]]; then
        backup_ssh_config "$repo_file" "$sys_file"
        echo "-> $repo_rel  =>  $sys_file"
        if ! $DRY_RUN; then
            mkdir -p "$(dirname "$sys_file")"
            # -p preserves mode: under umask 002 a bare cp yields 664, and ssh
            # refuses to start with a group-writable ~/.ssh/config.
            cp -p "$repo_file" "$sys_file"
        fi
    elif [[ "$action" == "to_repo" ]]; then
        echo "<- $sys_file  =>  $repo_rel"
        if ! $DRY_RUN; then
            mkdir -p "$(dirname "$repo_file")"
            cp -p "$sys_file" "$repo_file"
        fi
    fi
}

# Link the macOS 1Password socket to the path ssh/config uses on both platforms.
link_1password_agent() {
    local link="${HOME_DIR}/.1password/agent.sock"
    local target="${HOME_DIR}/Library/Group Containers/2BUA8C4S2C.com.1password/t/agent.sock"

    if [[ -S "$link" ]]; then
        log "OK (socket present): $link"
        return 0
    fi
    if [[ -e "$link" && ! -L "$link" ]]; then
        echo "WARNING: $link is not a symlink or socket; left as is" >&2
        return 0
    fi
    if [[ ! -S "$target" ]]; then
        echo "WARNING: 1Password agent socket not found; enable the SSH agent in 1Password and re-run" >&2
        return 0
    fi

    echo "-> $target  =>  $link"
    if ! $DRY_RUN; then
        mkdir -p "$(dirname "$link")"
        # -n: a stale link to a directory would otherwise be followed into it.
        ln -sfn "$target" "$link"
    fi
}

# Write the public keys the SSH configs name, from the agent. They are not
# versioned: the repo is public, and config.work is outside it.
write_pubkeys() {
    local sock="${HOME_DIR}/.1password/agent.sock"
    local configs=("${REPO_DIR}/ssh/config")
    local names name pub keys="" key

    [[ -f "${HOME_DIR}/.ssh/config.work" ]] && configs+=("${HOME_DIR}/.ssh/config.work")
    names=$(awk '$1 == "IdentityFile" && $2 ~ /\.pub$/ { sub(/.*\//, "", $2); sub(/\.pub$/, "", $2); print $2 }' \
        "${configs[@]}" | sort -u)

    for name in $names; do
        pub="${HOME_DIR}/.ssh/${name}.pub"
        if [[ -e "$pub" || -L "$pub" ]]; then
            log "OK (present): $pub"
            continue
        fi
        # The agent is not queried here: a dry run has not created its link yet.
        if $DRY_RUN; then
            echo "-> 1Password agent key $name (if available)  =>  $pub"
            continue
        fi
        if [[ -z "$keys" ]] && ! keys=$(SSH_AUTH_SOCK="$sock" ssh-add -L 2>/dev/null); then
            echo "WARNING: no keys from the 1Password agent; public keys not created" >&2
            return 0
        fi
        # Comments may contain spaces, so compare everything after the key blob.
        key=$(awk -v name="$name" '{ c = $0; sub(/^[^ ]+ [^ ]+ /, "", c) } c == name { print; exit }' <<< "$keys")
        if [[ -z "$key" ]]; then
            echo "WARNING: 1Password agent has no key named $name; $pub not created" >&2
            continue
        fi
        echo "-> 1Password agent key $name  =>  $pub"
        mkdir -p "$(dirname "$pub")"
        printf '%s\n' "$key" > "$pub"
    done
}

# Copy the untracked local-only files to Google Drive, never the reverse.
backup_to_drive() {
    local entry src dest

    if [[ ! -d "$DRIVE_DIR" ]]; then
        log "SKIP (no Google Drive): $DRIVE_DIR"
        return 0
    fi
    for entry in "${DRIVE_BACKUPS[@]}"; do
        src="${entry%%:*}"
        dest="${entry#*:}"
        if [[ ! -f "$src" ]]; then
            log "SKIP (not on system): $src"
            continue
        fi
        if cmp -s "$src" "$dest"; then
            log "OK (backed up): $src"
            continue
        fi
        echo "-> $src  =>  $dest"
        if ! $DRY_RUN; then
            mkdir -p "$(dirname "$dest")"
            # -p preserves mode 600; a bare cp would create the copy per umask.
            cp -p "$src" "$dest"
        fi
    done
}

if $DRY_RUN; then
    echo "=== DRY RUN ==="
fi

if [[ -n "$DIRECTION" ]]; then
    echo "Direction: $DIRECTION"
else
    echo "Direction: bidirectional (newer wins)"
fi
echo ""

synced=0
for mapping in "${MAPPINGS[@]}"; do
    repo_rel="${mapping%%:*}"
    sys_path="${mapping#*:}"
    repo_path="${REPO_DIR}/${repo_rel}"

    sync_file "$repo_path" "$sys_path"
    synced=$((synced + 1))
done

if [[ "$DIRECTION" != "pull" ]]; then
    if [[ "$(uname -s)" == "Darwin" ]]; then
        link_1password_agent
    fi
    write_pubkeys
fi

backup_to_drive

echo ""
echo "Checked $synced config mappings."
if $DRY_RUN; then
    echo "(dry run — no files were modified)"
fi

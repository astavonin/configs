# If you come from bash you might have to change your $PATH.
# export PATH=$HOME/bin:/usr/local/bin:$PATH

# Homebrew is set up in ~/.zprofile, which zsh reads for login shells only, so
# a non-login interactive shell starts without /opt/homebrew/bin -- and every
# guard below that probes for a brew-installed binary (fzf, tmux) then fails
# silently, skipping the feature rather than reporting anything. Re-apply here,
# where every interactive shell sees it. The PATH test stops login shells from
# prepending twice; the -x test keeps this inert on Linux, which shares
# this file.
if [[ -x /opt/homebrew/bin/brew && ":$PATH:" != *":/opt/homebrew/bin:"* ]]; then
    eval "$(/opt/homebrew/bin/brew shellenv)"
fi

# Path to your oh-my-zsh installation.
export ZSH="$HOME/.oh-my-zsh"

# Set name of the theme to load --- if set to "random", it will
# load a random theme each time oh-my-zsh is loaded, in which case,
# to know which specific one was loaded, run: echo $RANDOM_THEME
# See https://github.com/ohmyzsh/ohmyzsh/wiki/Themes
ZSH_THEME="robbyrussell"

# Set list of themes to pick from when loading at random
# Setting this variable when ZSH_THEME=random will cause zsh to load
# a theme from this variable instead of looking in $ZSH/themes/
# If set to an empty array, this variable will have no effect.
# ZSH_THEME_RANDOM_CANDIDATES=( "robbyrussell" "agnoster" )

# Uncomment the following line to use case-sensitive completion.
# CASE_SENSITIVE="true"

# Uncomment the following line to use hyphen-insensitive completion.
# Case-sensitive completion must be off. _ and - will be interchangeable.
# HYPHEN_INSENSITIVE="true"

# Uncomment one of the following lines to change the auto-update behavior
# zstyle ':omz:update' mode disabled  # disable automatic updates
# zstyle ':omz:update' mode auto      # update automatically without asking
# zstyle ':omz:update' mode reminder  # just remind me to update when it's time

# Uncomment the following line to change how often to auto-update (in days).
# zstyle ':omz:update' frequency 13

# Uncomment the following line if pasting URLs and other text is messed up.
# DISABLE_MAGIC_FUNCTIONS="true"

# Uncomment the following line to disable colors in ls.
# DISABLE_LS_COLORS="true"

# Uncomment the following line to disable auto-setting terminal title.
# DISABLE_AUTO_TITLE="true"

# Uncomment the following line to enable command auto-correction.
# ENABLE_CORRECTION="true"

# Uncomment the following line to display red dots whilst waiting for completion.
# You can also set it to another string to have that shown instead of the default red dots.
# e.g. COMPLETION_WAITING_DOTS="%F{yellow}waiting...%f"
# Caution: this setting can cause issues with multiline prompts in zsh < 5.7.1 (see #5765)
# COMPLETION_WAITING_DOTS="true"

# Uncomment the following line if you want to disable marking untracked files
# under VCS as dirty. This makes repository status check for large repositories
# much, much faster.
# DISABLE_UNTRACKED_FILES_DIRTY="true"

# Uncomment the following line if you want to change the command execution time
# stamp shown in the history command output.
# You can set one of the optional three formats:
# "mm/dd/yyyy"|"dd.mm.yyyy"|"yyyy-mm-dd"
# or set a custom format using the strftime function format specifications,
# see 'man strftime' for details.
# HIST_STAMPS="mm/dd/yyyy"

# Would you like to use another custom folder than $ZSH/custom?
# ZSH_CUSTOM=/path/to/new-custom-folder

# Which plugins would you like to load?
# Standard plugins can be found in $ZSH/plugins/
# Custom plugins may be added to $ZSH_CUSTOM/plugins/
# Example format: plugins=(rails git textmate ruby lighthouse)
# Add wisely, as too many plugins slow down shell startup.
plugins=(git aws docker golang encode64 colored-man-pages)

# Determine FPATH based on platform
if command -v brew >/dev/null 2>&1; then
    # macOS or Linuxbrew on Ubuntu
    brew_prefix="$(brew --prefix)"
    if [ -d "$brew_prefix/share/zsh/site-functions" ]; then
        FPATH="$brew_prefix/share/zsh/site-functions:$FPATH"
    fi
else
    # Ubuntu default Zsh function directory
    if [ -d "/usr/share/zsh/functions" ]; then
        FPATH="/usr/share/zsh/functions:$FPATH"
    fi
fi

source $ZSH/oh-my-zsh.sh

# User configuration

# export MANPATH="/usr/local/man:$MANPATH"

# You may need to manually set your language environment
# export LANG=en_US.UTF-8

# Preferred editor for local and remote sessions
# if [[ -n $SSH_CONNECTION ]]; then
#   export EDITOR='vim'
# else
#   export EDITOR='mvim'
# fi

# Compilation flags
# export ARCHFLAGS="-arch x86_64"

# Set personal aliases, overriding those provided by oh-my-zsh libs,
# plugins, and themes. Aliases can be placed here, though oh-my-zsh
# users are encouraged to define aliases within the ZSH_CUSTOM folder.
# For a full list of active aliases, run `alias`.
#
# Example aliases
# alias zshconfig="mate ~/.zshrc"
# alias ohmyzsh="mate ~/.oh-my-zsh"

 export PATH="$HOME/go/bin:$HOME/.local/bin:$PATH"

source $HOME/.zsh_local

eval "$(fzf --zsh)"

source $HOME/.cargo/env
source $HOME/.zshenv

# Auto-start tmux with C-b c layout (skip for JetBrains IDEs)
if [[ ! "$TERMINAL_EMULATOR" == "JetBrains"* ]]; then
    if command -v tmux &> /dev/null && [ -z "$TMUX" ]; then
        # attach-session picks the most recently used session and fails when
        # no server is running, which is the signal to build the layout.
        #
        # It also fails on the first try from a shell Ghostty has just spawned
        # -- rc=1, nothing on stderr -- with a live session sitting right there,
        # while an identical call a fraction of a second later attaches fine.
        # Retry before believing it: read as "no server", that transient failure
        # builds a second, duplicate session on every launch. Suspected cause is
        # Ghostty running the shell via "sh -c", leaving sh rather than zsh
        # owning the tty, but that is unconfirmed -- the retry is a workaround,
        # not a diagnosis.
        #
        # With a saved environment on disk, start a bare single-pane session
        # and let tmux-continuum refill it: resurrect overwrites the pane it
        # finds only when the server holds exactly one, so splitting first
        # would pin window 0 to this empty layout. Splits are the first-run
        # fallback.
        #
        # has-session guards the attach: attach-session starts a server even with
        # nothing to attach to, and each start launches another restore.
        _tmux_attach() { tmux has-session 2> /dev/null && tmux attach-session 2> /dev/null; }
        _tmux_attach \
            || { sleep 0.3; _tmux_attach; } \
            || { { [ -e ~/.local/share/tmux/resurrect/last ] \
                    || [ -e ~/.tmux/resurrect/last ]; } \
                && tmux new-session -d \
                && tmux attach-session; } \
            || tmux new-session \; \
                split-window -c ~ -h -l 45% \; \
                split-window -c ~ -v -l 25% \; \
                select-pane -t 0
    fi
fi

if [[ $(uname) == "Darwin" ]]; then
    export HOMEBREW_AUTO_UPDATE_SECS=3600
fi

alias vim='nvim'
alias ll='ls -ahl'

# Delete local branches whose remote tracking branch is gone
git-gone() {
    git fetch -p && git branch -vv | awk '/: gone]/{print $1}' | xargs -r git branch -D
}
export EDITOR='nvim'

# Alias batcat to bat if bat is not available but batcat is
if ! command -v bat &> /dev/null && command -v batcat &> /dev/null; then
    alias bat='batcat'
fi

# Tmux window creation functions
tm-new() {
    tmux send-keys C-b c
}

tm-ubuntu() {
    tmux new-window -n "SSH: Ubuntu" "ssh ubuntu"
}

tm-pi() {
    tmux new-window -n "SSH: Pi" "ssh pi"
}

tm-mac() {
    tmux new-window -n "SSH: Mac" "ssh mac"
}

# Sync current pane's cwd to all panes in a target window (default: current)
tm-sync() {
    [[ -z "$TMUX" ]] && { echo "tmw-sync: run inside tmux"; return 1; }

    local target_window="${1:-$(tmux display-message -p '#W')}"
    local current_pane="$(tmux display-message -p '#{pane_id}')"
    local cwd="$PWD"
    local escaped_cwd; escaped_cwd=$(printf '%q' "$cwd")

    tmux list-panes -F '#{window_name} #{pane_id}' |
        while read -r win pane; do
            [[ "$win" == "$target_window" && "$pane" != "$current_pane" ]] || continue
            tmux send-keys -t "$pane" "cd -- ${escaped_cwd}" C-m
        done
}

fpath=($fpath ~/.zsh/completion)
fpath=($fpath ~/.docker/completions)
autoload -Uz compinit
compinit

complete -C '/usr/local/bin/aws_completer' aws

zstyle ':completion:*:scp:*' remote-access yes

export NVM_DIR="$HOME/.nvm"
[ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # This loads nvm bash_completion

# opencode
export PATH=$HOME/.opencode/bin:$PATH

# kimi-code (not installed on every machine)
[[ -d "$HOME/.kimi-code/bin" ]] && export PATH="$HOME/.kimi-code/bin:$PATH"

# Claude Code — cumulative subagent cap per session (default 200).
# Counts agents spawned over a session's life, not concurrent ones, and never
# decrements. A multi-round review loop burns ~20 per issue; a long session
# across several issues exhausted the default mid-round on 2026-10-20.
export CLAUDE_CODE_MAX_SUBAGENTS_PER_SESSION=1000

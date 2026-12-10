# Loaded for every zsh invocation (interactive, non-interactive, scripts).
# Keep this minimal — heavier setup belongs in .zprofile or .zshrc.

# XDG base dirs.
export XDG_CONFIG_HOME="${XDG_CONFIG_HOME:-$HOME/.config}"
export XDG_CACHE_HOME="${XDG_CACHE_HOME:-$HOME/.cache}"
export XDG_DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
export XDG_STATE_HOME="${XDG_STATE_HOME:-$HOME/.local/state}"

# Editor / pager.
export EDITOR="emacsclient -a '' -c -t"
export VISUAL="$EDITOR"
# most if available, else less. less is universal; most adds colored man.
if (( $+commands[most] )); then
  export PAGER=most
else
  export PAGER=less
  export LESS='-FRX'
fi

# Truecolor everywhere we can.
export COLORTERM=truecolor

# Local bin first.
typeset -U path
path=(
  $HOME/.local/bin
  $HOME/go/bin
  /opt/homebrew/bin
  $path
)
export PATH

# Non-interactive shells (scripts, agents) skip .zshrc, so point them at the
# fixed ssh-agent socket that .zshrc keeps alive.
if [[ -O ~/.ssh/id_ed25519 && -S ~/.ssh/agent/sock ]]; then
  export SSH_AUTH_SOCK="$HOME/.ssh/agent/sock"
fi

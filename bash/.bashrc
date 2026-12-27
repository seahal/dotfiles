# ~/.bashrc: shared interactive Bash. No network, no output, no exec fish.
# Machine-specific settings go in ~/.bashrc.local (untracked).

# Non-interactive (scripts, `ssh host cmd`): do nothing.
[[ $- != *i* ]] && return

# --- Environment ---
case ":$PATH:" in
  *":$HOME/.local/bin:"*) ;;
  *) PATH="$HOME/.local/bin:$PATH" ;;
esac
export PATH
export PAGER=less
export EDITOR=nvim
export VISUAL=nvim

# --- History / shell options ---
HISTSIZE=10000
HISTFILESIZE=20000
HISTCONTROL=ignoreboth:erasedups
shopt -s histappend checkwinsize

# --- Completion (same path on Arch, Debian, RHEL) ---
[ -r /usr/share/bash-completion/bash_completion ] && . /usr/share/bash-completion/bash_completion

# --- Tools (skipped when missing) ---
command -v mise   >/dev/null && eval "$(mise activate bash)"
command -v zoxide >/dev/null && eval "$(zoxide init bash)"
command -v fzf    >/dev/null && eval "$(fzf --bash 2>/dev/null)"

# --- Aliases ---
if command -v eza >/dev/null; then
  alias ls='eza'
  alias ll='eza -ahl --git'
  alias lt='eza -T'
fi
command -v bat >/dev/null && alias cat='bat --paging=never'
alias nv='nvim'
alias e='emacsclient -t'

# --- Prompt: plain, 2 lines, exit status shown, no Starship ---
PS1='\n\[\e[1m\]\u@\h\[\e[0m\] \w$( s=$?; [ $s -ne 0 ] && printf " [%d]" $s )\n\$ '

# --- Machine-specific overrides (untracked) ---
[ -r "$HOME/.bashrc.local" ] && . "$HOME/.bashrc.local"

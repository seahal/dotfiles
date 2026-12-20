#!/usr/bin/env bash
# Run with bash scripts/setup-dev-fish.sh as the development user.
# Requires Fish compatible with Tide, GNU Stow, curl, git and fzf.
set -euo pipefail
# Fish is the login shell. Run bash -l for a secondary shell, exit to return.
if (( EUID == 0 )); then
    echo 'Run as the development user without sudo.' >&2
    exit 1
fi
cd "$(dirname "$0")/.."
for tool in fish stow curl git fzf bash getent; do
    command -v "$tool" >/dev/null || { echo "Missing: $tool" >&2; exit 1; }
done
fish_path=$(type -P fish)
account=$(id -un)
login_shell=$(getent passwd "$account" | cut -d: -f7)
if [[ -z "$login_shell" ]]; then
    echo 'Cannot determine current login shell.' >&2
    exit 1
fi
if [[ "$login_shell" != "$fish_path" ]]; then
    command -v chsh >/dev/null || { echo 'Missing: chsh' >&2; exit 1; }
    grep -Fxq "$fish_path" /etc/shells || {
        echo "$fish_path is not listed in /etc/shells" >&2
        exit 1
    }
fi
dir="$HOME/.config/fish"
[[ ${XDG_CONFIG_HOME:-$HOME/.config} == "$HOME/.config" ]] || {
    echo 'This Stow package requires ~/.config' >&2
    exit 1
}
fish --version
stow --target="$HOME" --no-folding --simulate --verbose fish
stow --target="$HOME" --no-folding fish
if ! fish -c 'type -q fisher'; then
    tmp=$(mktemp)
    trap 'rm -f "$tmp"' EXIT
    curl -fsSL https://raw.githubusercontent.com/jorgebucaran/fisher/main/functions/fisher.fish > "$tmp"
    fish -c 'source "$argv[1]"; and fisher update' "$tmp"
else
    fish -c 'fisher update'
fi
fish -c 'type -q fisher; and type -q tide'
if [[ ! -e "$dir/custom.fish" && ! -L "$dir/custom.fish" ]]; then
    (set -C; printf '%s\n' 'set -g tide_right_prompt_items status cmd_duration' > "$dir/custom.fish")
else
    echo 'Keeping custom.fish. For a compact prompt add: set -g tide_right_prompt_items status cmd_duration'
fi
fish -c 'type -q fisher; and type -q tide; and type -q bash'
if [[ "$login_shell" != "$fish_path" ]]; then
    chsh -s "$fish_path"
fi
echo 'Log in again for Fish. Run bash -l for Bash and exit to return to Fish.'
echo 'Start fish and run tide configure. Select a two-line prompt, then restart fish.'

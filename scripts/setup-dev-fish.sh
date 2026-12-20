#!/usr/bin/env bash
# Run with bash scripts/setup-dev-fish.sh as the development user.
# Requires Fish compatible with Tide, GNU Stow, curl, git and fzf.
set -euo pipefail
cd "$(dirname "$0")/.."
for tool in fish stow curl git fzf; do
    command -v "$tool" >/dev/null || { echo "Missing: $tool" >&2; exit 1; }
done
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
echo 'Start fish and run tide configure. Select a two-line prompt, then restart fish.'

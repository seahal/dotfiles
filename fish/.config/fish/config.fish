# ~/.config/fish/config.fish
# Shared across all machines. Machine-specific settings go in
# ~/.config/fish/custom.fish (not tracked), which is sourced last.
# Startup must stay silent and offline: no network, no plugin updates.

# --- Environment (all modes, including `ssh host cmd`) ---
fish_add_path --path $HOME/.local/bin

set -gx PAGER less
set -gx EDITOR nvim
set -gx VISUAL nvim

# mise: full activation for interactive shells, shims otherwise.
if type -q mise; and status is-interactive
    mise activate fish | source
else if type -q mise
    mise activate fish --shims | source
end

# --- Interactive only ---
if status is-interactive
    if type -q zoxide
        zoxide init fish | source
    end

    # abbrs
    abbr --add --global y spf
    abbr --add --global nv nvim
    abbr --add --global e 'emacsclient -t'

    # aliases
    if type -q eza
        alias ls='eza'
        alias ll='eza -ahl --git'
        alias lt='eza -T'
    end

    if type -q bat
        alias cat='bat --paging=never'
    end

    # Use trash-cli when available, otherwise the system rm.
    function rm
        if type -q trash-put
            trash-put $argv
        else
            command rm $argv
        end
    end
end

# --- Machine-specific overrides (untracked) ---
if test -r $__fish_config_dir/custom.fish
    source $__fish_config_dir/custom.fish
end

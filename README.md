# Dotfiles, Second Generation

This repository is the second generation of my personal dotfiles: a cleaner,
more modular home for the configuration that shapes my development environment.

Each top-level directory is a [GNU Stow](https://www.gnu.org/software/stow/)
package that mirrors its destination under `$HOME`. Stow links the files into
the home directory; Git keeps them versioned and portable.

## Packages

| Package | Contents |
| --- | --- |
| `fish` | Fish configuration (`config.fish`) and the Fisher plugin list (`fish_plugins`) |
| `bash` | A minimal, OS-independent `.bashrc` and `.bash_profile` |
| `ghostty` | Ghostty terminal configuration |
| `emacs` | Emacs configuration (`early-init.el` and `init.el`) |

Fish is the primary (login) shell. Bash is kept as a plain secondary shell that
works on its own when Fish or Fisher is unavailable.

## Toolchain Policy

- Git versions the dotfiles.
- GNU Stow places the dotfiles under `$HOME`. It does not install software.
- Native OS package managers install Fish, Stow and other system tools:
  `pacman` on Arch Linux, `apt` on Debian, `dnf` on RHEL-family systems,
  `pkg` on FreeBSD and Homebrew on macOS.
- Fisher restores the Fish plugins listed in `fish_plugins`.
- [mise](https://mise.jdx.dev/) manages language runtimes (Ruby, Node.js, Go,
  Rust, ...) and development CLIs. Its configuration is machine-specific and is
  not tracked here.

Package names per platform are tracked in
[docs/package-management.md](docs/package-management.md).

## Setting Up a New Machine

Run every step as your normal user, never as root. Nothing below runs
automatically at shell startup.

### 1. Install the system packages

Install at least `fish`, `git`, `stow`, `curl` and `mise`, plus the optional CLI
tools (`zoxide`, `fzf`, `eza`, `bat`, `fd`, `neovim`). See
[docs/package-management.md](docs/package-management.md).

Debian installs some tools under different command names. The shell
configuration only uses the usual names, so link them into `~/.local/bin` when
needed:

```sh
ln -s "$(command -v batcat)" ~/.local/bin/bat
ln -s "$(command -v fdfind)" ~/.local/bin/fd
```

On RHEL, Fish comes from EPEL or the Fish project's own repository. Enable it
deliberately; it is not part of the base system.

### 2. Get the repository

```sh
ghq get seahal/dotfiles
cd ~/Projects/ghq/github.com/seahal/dotfiles
```

### 3. Link the packages

Always preview first. Stow refuses to overwrite existing files and changes
nothing when it finds a conflict.

```sh
stow --target="$HOME" --no-folding --simulate --verbose fish bash ghostty emacs
```

If Stow reports a conflict, move the existing file aside, then run it again:

```sh
backup=~/.dotfiles-backup/$(date +%Y%m%d-%H%M%S)
mkdir -p "$backup"
mv ~/.bashrc "$backup"/          # repeat for each conflicting file
```

Then link for real:

```sh
stow --target="$HOME" --no-folding fish bash ghostty emacs
```

`--no-folding` is required. Without it Stow may link a whole directory such as
`~/.config/fish`, and files that Fisher or Fish generate there would be written
into this repository.

Only link the packages a machine needs. For example, a headless server does not
need `ghostty`, and a machine whose distribution ships its own Bash setup (such
as Omarchy) can leave `bash` unlinked.

### 4. Install Fisher and the plugins

This is the only step that downloads code. It fetches Fisher from a fixed
release tag instead of the moving `main` branch; check the tag on
[Fisher's releases](https://github.com/jorgebucaran/fisher/releases) before
running it.

```sh
fish -c 'curl -fsSL https://raw.githubusercontent.com/jorgebucaran/fisher/4.4.8/functions/fisher.fish | source; and fisher update'
```

`fisher update` reads `fish_plugins` and installs exactly that list. The
plugin files land in `~/.config/fish/{functions,conf.d,completions}`, outside
this repository.

### 5. Configure the prompt

Tide is configured per machine on purpose:

```sh
tide configure
```

The answers are stored in `~/.config/fish/fish_variables`, which is never
tracked.

### 6. Make Fish the login shell

Do this last, after Fish starts cleanly (`fish -i -c exit` prints nothing) and
`bash` still opens a working Bash.

```sh
grep -Fx "$(command -v fish)" /etc/shells    # must print the path
chsh -s "$(command -v fish)"
```

Log in again to apply. Use the full path: `chsh` and `/etc/shells` need it,
and login happens before your `PATH` is set.

## Machine-Specific Settings

Shared files must not contain machine-specific values or secrets. Each package
loads an optional, untracked local file last, so it can extend or override the
shared defaults:

| Tool | Local file |
| --- | --- |
| Fish | `~/.config/fish/custom.fish` |
| Bash (interactive) | `~/.bashrc.local` |
| Bash (login) | `~/.bash_profile.local` |
| Ghostty | `~/.config/ghostty/config.local` |
| Emacs | `~/.config/emacs/custom-local.el` |

These files live in the home directory, not in the repository, so they cannot
be committed by accident.

Generated state is also kept out of Git: `fish_variables`, the files Fisher
installs, Emacs `custom.el` and `elpa/`, and mise's configuration.

## Ghostty over SSH

Ghostty sets `TERM=xterm-ghostty`. A remote host without that terminfo entry
reports `'xterm-ghostty': unknown terminal type.`

The shared Ghostty configuration enables
`shell-integration-features = ssh-terminfo,ssh-env`. When you run `ssh` from a
Fish shell inside Ghostty, it installs the terminfo entry into the remote
user's `~/.terminfo` on first connection, and falls back to
`TERM=xterm-256color` if that fails. Do not override `TERM` in the shell
configuration.

To install the entry by hand:

```sh
infocmp -x xterm-ghostty | ssh HOST -- tic -x -
```

Check it on the remote host:

```sh
echo $TERM
infocmp xterm-ghostty >/dev/null && echo ok
```

## Updating

```sh
git -C ~/Projects/ghq/github.com/seahal/dotfiles pull
stow --target="$HOME" --no-folding --restow fish bash ghostty emacs
fish -c 'fisher update'      # plugins, only when you choose to
```

Shell startup never updates plugins and never accesses the network.

## Rollback and Recovery

Remove the links. The files in this repository stay untouched:

```sh
stow --target="$HOME" --delete fish bash ghostty emacs
```

Then restore any files you moved into `~/.dotfiles-backup/`.

If Fish is broken, start Bash without any startup files and switch the login
shell back:

```sh
bash --norc --noprofile
chsh -s /bin/bash
```

From another machine you can also run `ssh -t HOST bash --norc --noprofile -i`.

## Emacs Notes

Emacs uses the XDG location `~/.config/emacs`. A leftover `~/.emacs.d/init.el`
would take precedence over it, so that directory must not be recreated.

`init.el` loads `~/.config/emacs/custom-local.el` last for machine-specific
settings. Emacs also writes `custom.el` (from the Customize interface) and the
`elpa/` package tree into `~/.config/emacs`; both are deliberately untracked.

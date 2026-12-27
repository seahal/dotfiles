# ~/.bash_profile: login shells (bash -l, TTY/SSH when bash is the login shell)
[ -r "$HOME/.profile" ] && . "$HOME/.profile"
[ -r "$HOME/.bash_profile.local" ] && . "$HOME/.bash_profile.local"
[ -r "$HOME/.bashrc" ] && . "$HOME/.bashrc"

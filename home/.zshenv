export CLICOLOR=1
export COLORTERM="truecolor"
export DOSH_ENV="development"
export ALTERNATE_EDITOR="nano"
export EDITOR="emacsclient -t"
export VISUAL="emacsclient -t"
export HISTFILE=$HOME/.zsh_history
export HISTSIZE=10000
export LANG="en_US.UTF-8"
export LC_ALL="en_US.UTF-8"
export PATH="$HOME/.local/bin:$PATH"
export SAVEHIST=10000
export HOMEBREW_NO_ENV_HINTS=1
export HOMEBREW_NO_INSTALL_UPGRADE=true
export HOMEBREW_NO_AUTO_UPDATE=true

test -f "$HOME/.zshenv_private" && . "$HOME/.zshenv_private"
test -f "$HOME/.cargo/env" && . "$HOME/.cargo/env"

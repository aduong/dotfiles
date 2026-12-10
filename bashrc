# ~/.bashrc: executed by bash(1) for non-login shells.
# see /usr/share/doc/bash/examples/startup-files (in the package bash-doc)
# for examples

# If not running interactively, don't do anything
[ -z "$PS1" ] && return

# don't put duplicate lines or lines starting with space in the history.
# See bash(1) for more options
HISTCONTROL=ignoreboth

# append to the history file, don't overwrite it
shopt -s histappend

# for setting history length see HISTSIZE and HISTFILESIZE in bash(1)
HISTSIZE=100000
HISTFILESIZE=100000
HISTTIMEFORMAT="%F %T "

# check the window size after each command and, if necessary,
# update the values of LINES and COLUMNS.
shopt -s checkwinsize

# make less more friendly for non-text input files, see lesspipe(1)
[ -x /usr/bin/lesspipe ] && eval "$(SHELL=/bin/sh lesspipe)"

# set variable identifying the chroot you work in (used in the prompt below)
if [ -z "$debian_chroot" ] && [ -r /etc/debian_chroot ]; then
  debian_chroot=$(cat /etc/debian_chroot)
fi

# set a fancy prompt (non-color, unless we know we "want" color)
case "$TERM" in
  xterm-*color) color_prompt=yes ;;
esac

if [ -n "$force_color_prompt" ]; then
  if [ -x /usr/bin/tput ] && tput setaf 1 >&/dev/null; then
    # We have color support; assume it's compliant with Ecma-48
    # (ISO/IEC-6429). (Lack of such support is extremely rare, and such
    # a case would tend to support setf rather than setaf.)
    color_prompt=yes
  else
    color_prompt=
  fi
fi

if [ "$color_prompt" = yes ]; then
  PS1='${debian_chroot:+($debian_chroot)}\[\033[01;32m\]\u@\h\[\033[00m\]:\[\033[01;34m\]\w\[\033[00m\]$(__git_ps1)\$ '
else
  PS1='${debian_chroot:+($debian_chroot)}\u@\h:\w$(__git_ps1)\$ '
fi
unset color_prompt force_color_prompt

# Alias definitions.
if [ -f ~/.bash_aliases ]; then
  . ~/.bash_aliases
fi

# Function definitions, for when aliases just don't do it.
if [ -f ~/.bash_functions ]; then
  . ~/.bash_functions
fi

# enable programmable completion features (you don't need to enable
# this, if it's already enabled in /etc/bash.bashrc and /etc/profile
# sources /etc/bash.bashrc).
if [ -f /etc/bash_completion ] && ! shopt -oq posix; then
  . /etc/bash_completion
fi

# point to local TeX libraries
export TEXMFHOME="$HOME/.local/share/texmf"

# point to local R libraries
export R_LIBS="$HOME/.local/lib/R"

export EDITOR='emacsclient'

bind '"\e[Z":menu-complete'

export LD_LIBRARY_PATH=/usr/local/lib

export LOCALE_ARCHIVE=/usr/lib/locale/locale-archive

if [ -d /opt/go/current/bin ]; then
  export PATH="/opt/go/current/bin:$PATH"
fi

if [ -d ~/go/bin ]; then
  export PATH="$HOME/go/bin/:$PATH"
fi

if [ -d /opt/rust/bin ]; then
  export PATH="/opt/rust/bin:$PATH"
fi

if [ -d ~/.cargo/bin ]; then
  export PATH="$HOME/.cargo/bin:$PATH"
fi

# This bashrc is a machine-independent one.
# If there's a more local one, let's source it.
if [ -f ~/.bashrc.local ]; then
  . ~/.bashrc.local
fi

# add local bin to the path if it exists
if [ -d ~/.local/bin ]; then
  export PATH="$HOME/.local/bin:$PATH"
fi

export DOCKER_BUILDKIT=1

eval "$(starship init bash)"

export NVM_DIR="$HOME/.nvm"
[ -s "$NVM_DIR/nvm.sh" ] && . "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && . "$NVM_DIR/bash_completion"  # This loads nvm bash_completion

eval "$(fzf --bash)"

[[ -e ~/snap/bitwarden/current/.bitwarden-ssh-agent.sock ]] && export SSH_AUTH_SOCK=~/snap/bitwarden/current/.bitwarden-ssh-agent.sock
[[ -e ~/.bitwarden-ssh-agent.sock ]] && export SSH_AUTH_SOCK=~/.bitwarden-ssh-agent.sock

[[ -e ~/.nix-profile/share/autojump/autojump.bash ]] && . ~/.nix-profile/share/autojump/autojump.bash

export LADSPA_PATH=/usr/local/lib/ladspa:/usr/lib/ladspa
eval "$(direnv hook bash)"
export CLAUDE_ENV_FILE="$HOME/.claude/direnv.sh"

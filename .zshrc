# Powerlevel10k instant prompt disabled; using Starship (see below).

#(cat ~/.cache/wal/sequences &)
#
#
# Vertical Bar Cursor
#echo '\e[5 q'
#
# aliases
alias ls="eza --icons"
#alias ls="colorls"
alias gc="git clone"
alias gco="git checkout"
alias gl="git log --oneline"
alias v="nvim"
#alias cls="clear"
alias cd="z"
alias cat="bat"
alias bp="bpython"
alias df="duf"
alias xxd="hexyl"
alias lg="lazygit"
alias diff="diff-so-fancy"
alias k="kubectl"
alias ipy="ipython"
alias vt="vagrant"
alias cclip='xclip -selection clipboard'
#alias man="tldr"
alias grep="rg"
alias db="distrobox"

export EDITOR='nvim'
export TERM='xterm-256color'

# colored outputs
alias ip='ip -color=auto'
export MANPAGER="less -R --use-color -Dd+r -Du+b"
alias diff='diff --color=auto'
# set paths
export PATH="/home/snapdgn/.local/bin/:$PATH"
export PATH="/home/snapdgn/.cargo/bin/:$PATH"
export PATH="/home/snapdgn/.local/share/gem/ruby/3.0.0/bin:$PATH"
export PATH=$PATH:/home/snapdgn/.ghcup/ghc/9.2.8/bin/
export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:$PATH"

#ENV Variables
#export BITIA_SERVER="https://public.bitia.link/api/v1"
#export BITIA_SERVER="http://localhost:3141"
#export BITIA_SERVER="http://192.168.0.101:3141"
#
# use zoxide
#eval "$(direnv hook zsh)"

## var colors
#source $(dirname $(gem which colorls))/tab_complete.sh

# Lightweight zsh plugins loaded directly (no zinit/plugin-manager hooks).
# Preload zsh/parameter so syntax-highlighting skips a slow autoload probe.
zmodload zsh/parameter
# MANUAL_REBIND avoids re-binding autosuggest widgets on every prompt.
export ZSH_AUTOSUGGEST_MANUAL_REBIND=1
source "$HOME/.local/share/zinit/plugins/zsh-users---zsh-autosuggestions/zsh-autosuggestions.zsh"
source "$HOME/.local/share/zinit/plugins/zsh-users---zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"

eval "$(zoxide init zsh)"

#plugins end
#
# Starship prompt (lean config).
# Config: ~/.config/starship.toml; customize with `starship preset` or edit it.
# GIT_CONFIG_NOSYSTEM=1 is only for Starship: reading macOS's system gitconfig
# makes its git-repo discovery take ~60ms per prompt; git itself keeps normal config.
eval "$(GIT_CONFIG_NOSYSTEM=1 starship init zsh)"
PROMPT=${PROMPT//\/opt\/homebrew\/bin\/starship/GIT_CONFIG_NOSYSTEM=1 \/opt\/homebrew\/bin\/starship}
# No right prompt configured, so don't spawn a second starship per prompt.
RPROMPT=''


# Added by Antigravity CLI installer
export PATH="/Users/snapdgn/.local/bin:$PATH"

# opencode
export PATH=/Users/snapdgn/.opencode/bin:$PATH

# pnpm
export PNPM_HOME='/Users/snapdgn/Library/pnpm'
case ":$PATH:" in
  ":$PNPM_HOME/bin:"*) ;;
  *) export PATH="$PNPM_HOME/bin:$PATH" ;;
esac
# pnpm end

# Enter the restricted agent workspace on t480
alias hagent='ssh -t homelab-lan '\''sudo -u agent /usr/local/bin/agent-shell'\'''

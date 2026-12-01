export TERM=xterm-256color
export COLORTERM=truecolor
export PS1='$(pwd)$ '
export HOMEBREW_NO_AUTO_UPDATE=1
export COMPOSE_MENU=0
export PATH="$HOME/.opencode/bin":"/opt/homebrew/bin":"$HOME/.local/bin":$PATH
export XDG_CONFIG_HOME=$HOME/.config
alias  tmux="tmux new-session -A -s main"
alias  emacs="emacs -nw"

source $HOME/.secrets.env


export NVM_DIR="$HOME/.config/nvm"
[ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # This loads nvm bash_completion

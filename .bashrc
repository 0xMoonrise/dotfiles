# Keep tmux's TERM: ssh forwards it, so remote hosts know we are inside tmux
[[ "$TERM" == @(tmux|screen)* ]] || export TERM=xterm-256color
export PKG_CONFIG_PATH="/usr/local/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
export PATH="$HOME/.local/bin:$PATH"

path_add() {
    local dir="$1"

    [[ -d "$dir" ]] || return

    case ":$PATH:" in
        *":$dir:"*) return ;;
    esac

    PATH="$PATH:$dir"
}

path_add /usr/local/go/bin
path_add "$HOME/go/bin"

export PATH

PS1='[\u@\h \W]\n\$ '

bind '"\e[A": history-search-backward'
bind '"\e[B": history-search-forward'

# Share history between all open shells: at each prompt, save ours and read theirs
shopt -s histappend
if [[ "$PROMPT_COMMAND" != *"history -a"* ]]; then
    PROMPT_COMMAND="history -a; history -n${PROMPT_COMMAND:+; $PROMPT_COMMAND}"
fi

# Use the daemon; without one, or with any option (-Q, --batch...), run Emacs itself
function emacs {
    if [[ " $*" == *" -"* ]]; then
        command emacs "$@"
    else
        emacsclient --tty --alternate-editor='emacs -nw' "$@"
    fi
}

alias emacsv='emacsclient --create-frame --alternate-editor=emacs'
alias ls='ls --color=auto'

open_crypto() {
    local disk="$1"
    local mapper="vault"
    local mountpoint="/mnt/usb"

    if [[ -z "$disk" ]]; then
        echo "Usage: open_crypto <device>"
        return 1
    fi

    if [[ -e "/dev/mapper/$mapper" ]]; then
        echo "LUKS device '$mapper' is already open"
    else
        sudo cryptsetup luksOpen "$disk" "$mapper" || return 1
    fi

    if mountpoint -q "$mountpoint"; then
        echo "Vault is already mounted at $mountpoint"
        return 0
    fi

    sudo mount "/dev/mapper/$mapper" "$mountpoint" || {
        echo "Error: failed to mount $mountpoint"
        return 1
    }

    echo "Vault mounted at $mountpoint"
}

close_crypto() {
    local disk="$1"
    local mapper="vault"
    local mountpoint="/mnt/usb"

    if mountpoint -q "$mountpoint"; then
        sudo umount "$mountpoint" || return 1
    fi

    if [[ -e "/dev/mapper/$mapper" ]]; then
        sudo cryptsetup luksClose "$mapper" || return 1
    fi

    if [[ -n "$disk" ]]; then
        sudo udisksctl power-off -b "$disk" || return 1
    fi

    echo "Vault closed and device powered off"
}

ps-mem() {
    if [[ $# -eq 0 ]]; then
        echo "Usage: ps-mem <PID>"
        return 1
    fi

    local pid="$1"

    if ! ps -p "$pid" > /dev/null 2>&1; then
        echo "Process $pid does not exist"
        return 1
    fi

    ps -p "$pid" \
        -o pid,comm,rss,size,vsize,pmem,time \
        --no-headers |
    while read -r pid comm rss size vsize pmem time; do
        printf "PID: %-6s\n" "$pid"
        printf "Command: %-10s\n" "$comm"
        printf "RSS: %-8s\n" "$(numfmt --to=iec "$(("$rss" * 1024))" 2>/dev/null)"
        printf "SIZE: %-8s\n" "$(numfmt --to=iec "$(("$size" * 1024))" 2>/dev/null)"
        printf "VIRT: %-8s\n" "$(numfmt --to=iec "$(("$vsize" * 1024))" 2>/dev/null)"
        printf "%%MEM: %-4s%%\n" "$pmem"
        printf "TIME: %s\n" "$time"
    done
}

if [[ $- == *i* ]] &&
   [[ -z "$TMUX" ]] &&
   [[ -z "$SSH_CONNECTION" ]]
then
    tmux new-session -A -s base
fi

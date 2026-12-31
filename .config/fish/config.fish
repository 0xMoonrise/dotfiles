# Main fish settings
set fish_greeting ""

function fish_prompt
  set dir (basename $PWD)
  if test $PWD = $HOME
    set dir "~"
  end

  echo -n "["
  set_color green
  echo -n "$USER"
  set_color yellow
  echo -n "@"

  switch $hostname
    case offsec-01
      set_color cyan
    case server-01
      set_color red
    case '*'
      set_color purple
  end
  echo -n "$hostname"
  set_color normal

  echo -n " $dir]"
  echo -n "\$ "
end

set -e GOROOT
set -gx PATH $PATH /usr/local/go/bin
set -gx GOPATH $HOME/go

bind \cd ''

set -x PKG_CONFIG_PATH /usr/local/lib/pkgconfig $PKG_CONFIG_PATH
# quality of life aliases

# Use the daemon; without one, or with any option (-Q, --batch...), run Emacs itself
function emacs --wraps emacs
  if string match -qr '^-' -- $argv
    command emacs $argv
  else
    emacsclient --tty --alternate-editor='emacs -nw' $argv
  end
end

alias emacsv='emacsclient --create-frame --alternate-editor=emacs'

# useful variables
# Keep tmux's TERM: ssh forwards it, so remote hosts know we are inside tmux
if not string match -qr '^(tmux|screen)' -- "$TERM"
  set -gx TERM xterm-256color
end

# functions and utility code
function set-inet
  tmux set-option -g update-environment "INET $argv[1]"
end

function download_pdf
  wget $argv -P /opt/lectures/
end

function upload_archive
  curl -v -X POST http://localhost:8080/upload -F "file=@$argv"
end

# Share history between all open shells: after each command, change a universal
# variable; every other fish sees the change, even while idle, and reloads
if status is-interactive
  function __history_announce --on-event fish_postexec
    set -U __history_changed $fish_pid-(random)
  end
  function __history_sync --on-variable __history_changed
    history merge
  end

  # fish skips a second merge within the same second, so quick commands can be
  # missed: merge again when Up starts a search
  functions -q __up_or_search; or functions --copy up-or-search __up_or_search
  function up-or-search
    if not commandline --search-mode; and not commandline --paging-mode
      history merge
    end
    __up_or_search
  end
end

# Start tmux, unless we are already in one, here or on the machine we ssh from
if status is-interactive
  and not set -q TMUX
  and not set -q NO_TMUX
  and not string match -qr '^(tmux|screen)' -- "$TERM"
  and begin
    test $hostname = "server-01"
    or not set -q SSH_CONNECTION
  end
  # Name the session: a plain `attach` could land in the "emacs" one
  tmux new-session -A -s base
end

function envsource
  set -f envfile "$argv"
  if not test -f "$envfile"
    echo "Unable to load $envfile"
    return 1
  end
  while read line
    if not string match -qr '^#|^$' "$line"
      set item (string split -m 1 '=' $line)
      set -gx $item[1] $item[2]
      echo "Exported key $item[1]"
    end
  end < "$envfile"
end

function open_crypto
  set disk $argv[1]

  if test -z "$disk"
    echo "Usage: open_crypto /dev/sdX1" >&2
    return 1
  end

  if not test -b $disk
    echo "Error: $disk is not a block device" >&2
    return 1
  end

  # already open? (check the device node directly, no cryptsetup lookup needed)
  if not test -e /dev/mapper/vault
    sudo cryptsetup luksOpen $disk vault
    or begin
      echo "Error: luksOpen failed" >&2
      return 1
    end
  else
    echo "vault is already open, skipping luksOpen"
  end

  if not mountpoint -q /mnt/usb
    sudo mkdir -p /mnt/usb
    sudo mount /dev/mapper/vault /mnt/usb/
    or begin
      echo "Error: mount failed" >&2
      return 1
    end
  else
    echo "/mnt/usb is already mounted, skipping mount"
  end

  sudo chown -R 1000:1000 /mnt/usb/
end

function close_crypto
  set disk $argv[1]

  if test -z "$disk"
    echo "Usage: close_crypto /dev/sdX1" >&2
    return 1
  end

  set base_disk (string replace -r '[0-9]+$' '' $disk)

  if mountpoint -q /mnt/usb
    sudo umount /mnt/usb/
    or begin
      echo "Error: umount failed (something holding the mountpoint open? check with lsof/fuser)" >&2
      return 1
    end
  else
    echo "/mnt/usb is not mounted, skipping umount"
  end

  if test -e /dev/mapper/vault
    sudo cryptsetup luksClose /dev/mapper/vault
    or begin
      echo "Error: luksClose failed" >&2
      return 1
    end
  else
    echo "vault is not active, skipping luksClose"
  end

  if not test -b $base_disk
    echo "Error: $base_disk does not exist, cannot power off" >&2
    return 1
  end

  if test (cat /sys/block/(basename $base_disk)/removable) = "1"
    udisksctl power-off -b $base_disk
    or echo "Warning: power-off failed, check manually before unplugging" >&2
  else
    echo "Warning: $base_disk is not marked removable; the kernel won't allow power-off/eject."
    echo "It's already unmounted and closed, so it's safe to unplug physically."
  end
end

function ps-mem
  if test (count $argv) -eq 0
    echo "Usage: ps-mem <PID>"
    return 1
  end

  set pid $argv[1]

  if not ps -p $pid > /dev/null 2>&1
    echo "Process $pid does not exist"
    return 1
  end

  ps -p $pid -o pid,comm,rss,size,vsize,pmem,time --no-headers | \
    while read pid comm rss size vsize pmem time
      printf "PID: %-6s\n" "$pid"
      printf "Command: %-10s\n" "$comm"
      printf "RSS: %-8s\n" (numfmt --to=iec (math "$rss * 1024") 2>/dev/null)
      printf "SIZE: %-8s\n" (numfmt --to=iec (math "$size * 1024") 2>/dev/null)
      printf "VIRT: %-8s\n" (numfmt --to=iec (math "$vsize * 1024") 2>/dev/null)
      printf "%%MEM: %-4s%%\n" "$pmem"
      printf "TIME: %s\n" "$time"
    end
end

function get_mask
  python3 -c 'import ipaddress,sys; print(ipaddress.IPv4Network(f"0.0.0.0/{sys.argv[1].lstrip("/")}").netmask)' $argv[1]
end

function get_mac
  python3 -c "
import sys
import random
oui = sys.argv[1]  # reemplaza con el OUI real de tu celular
suffix = ':'.join(f'{random.randint(0,255):02x}' for _ in range(3))
print(f'{oui}:{suffix}')
" $argv[1]
end
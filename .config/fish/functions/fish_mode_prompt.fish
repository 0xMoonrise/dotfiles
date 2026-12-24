function fish_mode_prompt
  fish_default_mode_prompt

  if not test -e /sys/class/net/tun0
    set -e LHOST
    return
  end

  set -l ip (ip -4 -o addr show dev tun0 2>/dev/null | string match -rg 'inet ([\d.]+)')
  if test -z "$ip"
    set -e LHOST
    return
  end

  set -gx LHOST $ip
  set -q VPN_PROMPT_HIDE; and return

  set_color yellow
  echo -n "($ip) "
  set_color normal
end
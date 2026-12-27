### Some tasks that I might need to configure
Change the network interface name:
```bash
sudo nano /etc/udev/rules.d/10-network.rules
```
add the content
```bash
SUBSYSTEM=="net", ACTION=="add", ATTR{address}=="MAC", NAME="eth0"
SUBSYSTEM=="net", ACTION=="add", ATTR{address}=="MAC", NAME="wlan0"
```
Create a backup from device:
```bash
sudo dd if=/dev/sdX bs=4M | pv -s $(sudo blockdev --getsize64 /dev/sdX) | gzip -9 > $(date --iso).img.gz
```
Restore a backup from `.img.gz`
```bash
zcat .img.gz | pv -s $(sudo blockdev --getsize64 /dev/sdX) |  dd of=/dev/sdX
```

Packages that might I use:
```
xclip
zsh-autosuggestions
net-tools
mkinitcpio-firmware
```

### Disable GDM Login Screen Suspend on AC Power
```bash
sudo mkdir -p /etc/dconf/db/gdm.d
sudo tee /etc/dconf/db/gdm.d/00-no-sleep-ac <<'EOF'
[org/gnome/settings-daemon/plugins/power]
sleep-inactive-ac-type='nothing'
sleep-inactive-ac-timeout=0
EOF

sudo dconf update
sudo systemctl restart gdm
```

### Disable Sleep on AC Power (Logged-In Session)
```bash
gsettings set org.gnome.settings-daemon.plugins.power sleep-inactive-ac-type 'nothing'
gsettings set org.gnome.settings-daemon.plugins.power sleep-inactive-ac-timeout 0
```

### Ignore Lid Switch (logind)
All three keys are required: when the KVM switches away, the external
monitors disappear and logind stops considering the laptop "docked",
falling back to `HandleLidSwitch` / `HandleLidSwitchExternalPower`.

Keep a single drop-in — check for leftovers first:
```bash
systemd-analyze cat-config systemd/logind.conf | grep -E "^# /|Lid"
```

```bash
sudo mkdir -p /etc/systemd/logind.conf.d
sudo tee /etc/systemd/logind.conf.d/99-lid.conf <<'EOF'
[Login]
HandleLidSwitch=ignore
HandleLidSwitchExternalPower=ignore
HandleLidSwitchDocked=ignore
EOF
sudo systemctl restart systemd-logind   # may end the graphical session
```

Verify:
```bash
busctl get-property org.freedesktop.login1 /org/freedesktop/login1 \
  org.freedesktop.login1.Manager HandleLidSwitch   # expect: s "ignore"
```

**Note:** With `HandleLidSwitch=ignore` the laptop will NOT suspend on
lid close even on battery. Don't bag it closed while unplugged.

### Disable GNOME Auto-Lock
GNOME locks the session when the lid is closed and no external monitor
is present (happens on every KVM switch).
```bash
gsettings set org.gnome.desktop.screensaver lock-enabled false
```
**Note:** Global setting — no lock on AC or battery, including after
resume from suspend.

### Fix Black Screens After KVM Switch (DRM Re-detect)
The driver misses the hotplug event when switching back, so outputs stay
`disconnected`. Forcing `detect` on the connectors brings them back.

Diagnose:
```bash
for p in /sys/class/drm/card*-*/status; do echo "$p: $(cat $p)"; done
```

Script:
```bash
sudo tee /usr/local/bin/drm-redetect <<'EOF'
#!/bin/sh
# Wait for the KVM to finish switching, then force detect on disconnected external ports
sleep 2
for p in /sys/class/drm/card*-*/status; do
  case "$p" in *eDP*) continue ;; esac
  [ "$(cat "$p")" = "disconnected" ] && echo detect > "$p" && echo "redetect: $p"
done
EOF
sudo chmod +x /usr/local/bin/drm-redetect
```

Service:
```bash
sudo tee /etc/systemd/system/drm-redetect.service <<'EOF'
[Unit]
Description=Force DRM connector re-detection (KVM hotplug fix)

[Service]
Type=oneshot
ExecStart=/usr/local/bin/drm-redetect
EOF
```

Trigger on USB add (KVM switching keyboard/mouse back):
```bash
sudo tee /etc/udev/rules.d/99-kvm-redetect.rules <<'EOF'
ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", TAG+="systemd", ENV{SYSTEMD_WANTS}+="drm-redetect.service"
EOF
sudo systemctl daemon-reload
sudo udevadm control --reload
```

Verify (switch KVM away and back while watching):
```bash
journalctl -u drm-redetect.service -f
```
`inactive (dead)` / `static` in `systemctl status` is normal for a oneshot unit.

### Auto Power State Switching

```bash
sudo tee /etc/udev/rules.d/99-power-auto.rules >/dev/null <<'EOF'
# Charger plugged in: performance
SUBSYSTEM=="power_supply", ACTION=="change", ATTR{type}=="Mains", ATTR{online}=="1", RUN+="/usr/bin/systemd-run --no-block --collect /usr/bin/busctl set-property net.hadess.PowerProfiles /net/hadess/PowerProfiles net.hadess.PowerProfiles ActiveProfile s performance"

# Charger unplugged: power-saver
SUBSYSTEM=="power_supply", ACTION=="change", ATTR{type}=="Mains", ATTR{online}=="0", RUN+="/usr/bin/systemd-run --no-block --collect /usr/bin/busctl set-property net.hadess.PowerProfiles /net/hadess/PowerProfiles net.hadess.PowerProfiles ActiveProfile s power-saver"
EOF
```

Load the rules and apply them now

```bash
sudo udevadm control --reload
sudo udevadm trigger --subsystem-match=power_supply --action=change
```

troubleshoot

```bash
journalctl -b | grep -iE "busctl|systemd-run|avc"
```

service

```bash
busctl list | grep -i powerprofiles
```

### Off-topic

```bash
cryptomount -a
insmod normal
normal
```

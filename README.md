# Dotfiles

Personal setup notes: system configuration, fixes, and recovery commands.

## Table of Contents

- [Packages](#packages)
- [Disk Backup and Restore](#disk-backup-and-restore)
- [Network Interface Names](#network-interface-names)
- [Power and Sleep](#power-and-sleep)
  - [GNOME Session](#gnome-session)
  - [GDM Login Screen](#gdm-login-screen)
  - [Lid Switch](#lid-switch)
  - [Automatic Power Profiles](#automatic-power-profiles)
- [KVM Black Screen Fix](#kvm-black-screen-fix)
- [GRUB Rescue](#grub-rescue)

## Packages

```
xclip
zsh-autosuggestions
net-tools
mkinitcpio-firmware
pv
```

`mkinitcpio-firmware` is in the AUR. `pv` is used by the backup commands below.

## Disk Backup and Restore

Find the device with `lsblk` and replace `sdX`. Unmount it first.

Backup:

```bash
sudo dd if=/dev/sdX bs=4M | pv -s $(sudo blockdev --getsize64 /dev/sdX) | gzip -9 > $(date --iso).img.gz
```

Restore (**overwrites everything on `/dev/sdX`**):

```bash
pv YYYY-MM-DD.img.gz | zcat | sudo dd of=/dev/sdX bs=4M iflag=fullblock conv=fsync
```

## Network Interface Names

Replace each `MAC` with the interface address in lowercase (see `ip link`), then reboot.

```bash
sudo tee /etc/udev/rules.d/10-network.rules <<'EOF'
SUBSYSTEM=="net", ACTION=="add", ATTR{address}=="MAC", NAME="eth0"
SUBSYSTEM=="net", ACTION=="add", ATTR{address}=="MAC", NAME="wlan0"
EOF
```

## Power and Sleep

### GNOME Session

Disable sleep on AC power:

```bash
gsettings set org.gnome.settings-daemon.plugins.power sleep-inactive-ac-type 'nothing'
gsettings set org.gnome.settings-daemon.plugins.power sleep-inactive-ac-timeout 0
```

Disable auto-lock. GNOME otherwise locks on every KVM switch, because the lid is closed and no external monitor is present:

```bash
gsettings set org.gnome.desktop.screensaver lock-enabled false
```

> **Note:** This is global: no lock on AC or battery, including after resume from suspend.

### GDM Login Screen

Disable sleep on AC power at the login screen:

```bash
sudo mkdir -p /etc/dconf/db/gdm.d
sudo tee /etc/dconf/db/gdm.d/00-no-sleep-ac <<'EOF'
[org/gnome/settings-daemon/plugins/power]
sleep-inactive-ac-type='nothing'
sleep-inactive-ac-timeout=0
EOF
sudo dconf update
sudo systemctl restart gdm   # ends the graphical session
```

### Lid Switch

All three keys are required: when the KVM switches away, the external monitors disappear and logind stops treating the laptop as docked, falling back to the other two.

Keep a single drop-in. Check for leftovers first:

```bash
systemd-analyze cat-config systemd/logind.conf | grep -E "^# /|Lid"
```

Configure:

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

Verify (expect `s "ignore"`):

```bash
busctl get-property org.freedesktop.login1 /org/freedesktop/login1 \
  org.freedesktop.login1.Manager HandleLidSwitch
```

> **Warning:** The laptop will not suspend on lid close, even on battery. Don't bag it closed while unplugged.

### Automatic Power Profiles

Use `performance` when plugged in and `power-saver` on battery.

Check that the power profiles service is available:

```bash
busctl list | grep -i powerprofiles
```

Create the rules:

```bash
sudo tee /etc/udev/rules.d/99-power-auto.rules >/dev/null <<'EOF'
# Charger plugged in: performance
SUBSYSTEM=="power_supply", ACTION=="change", ATTR{type}=="Mains", ATTR{online}=="1", RUN+="/usr/bin/systemd-run --no-block --collect /usr/bin/busctl set-property net.hadess.PowerProfiles /net/hadess/PowerProfiles net.hadess.PowerProfiles ActiveProfile s performance"

# Charger unplugged: power-saver
SUBSYSTEM=="power_supply", ACTION=="change", ATTR{type}=="Mains", ATTR{online}=="0", RUN+="/usr/bin/systemd-run --no-block --collect /usr/bin/busctl set-property net.hadess.PowerProfiles /net/hadess/PowerProfiles net.hadess.PowerProfiles ActiveProfile s power-saver"
EOF
```

Load and apply:

```bash
sudo udevadm control --reload
sudo udevadm trigger --subsystem-match=power_supply --action=change
```

Troubleshoot:

```bash
journalctl -b | grep -iE "busctl|systemd-run|avc"
```

## KVM Black Screen Fix

The driver misses the hotplug event when the KVM switches back, so outputs stay `disconnected`. Forcing `detect` on the connectors brings them back.

Diagnose:

```bash
for p in /sys/class/drm/card*-*/status; do echo "$p: $(cat "$p")"; done
```

1. Create the script:

```bash
sudo tee /usr/local/bin/drm-redetect <<'EOF'
#!/bin/sh
# Wait for the KVM to finish switching, then force detect on disconnected external ports
sleep 2
for p in /sys/class/drm/card*-*/status; do
  case "$p" in *eDP*) continue ;; esac
  if [ "$(cat "$p")" = "disconnected" ]; then
    echo detect > "$p" && echo "redetect: $p"
  fi
done
EOF
sudo chmod +x /usr/local/bin/drm-redetect
```

2. Create the service:

```bash
sudo tee /etc/systemd/system/drm-redetect.service <<'EOF'
[Unit]
Description=Force DRM connector re-detection (KVM hotplug fix)

[Service]
Type=oneshot
ExecStart=/usr/local/bin/drm-redetect
EOF
```

3. Trigger it when a USB device is added (the KVM switching the keyboard and mouse back):

```bash
sudo tee /etc/udev/rules.d/99-kvm-redetect.rules <<'EOF'
ACTION=="add", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", TAG+="systemd", ENV{SYSTEMD_WANTS}+="drm-redetect.service"
EOF
sudo systemctl daemon-reload
sudo udevadm control --reload
```

4. Verify by switching the KVM away and back while watching:

```bash
journalctl -u drm-redetect.service -f
```

`inactive (dead)` / `static` in `systemctl status` is normal for a oneshot unit.

## GRUB Rescue

Unlock the encrypted disk and return to the normal menu from the GRUB rescue prompt:

```
cryptomount -a
insmod normal
normal
```

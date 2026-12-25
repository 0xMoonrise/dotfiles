#!/usr/bin/env bash
set -euo pipefail

PROXY="${PROXY:-http://127.0.0.1:8080}"
D="$(mktemp -d "$HOME/crproxy.XXXXXX")"
trap 'rm -rf -- "$D"' EXIT

BROWSER="$(command -v chromium || command -v chromium-browser || command -v google-chrome)" \
  || { echo "No Chromium-based browser found" >&2; exit 1; }

curl -fsS --noproxy '*' "$PROXY/ca.pem" -o "$D/ca.pem"

mkdir -p "$D/.pki/nssdb"
certutil -N -d "sql:$D/.pki/nssdb" --empty-password
certutil -A -a -n "Proxy CA" -t "C,," -i "$D/ca.pem" -d "sql:$D/.pki/nssdb"

HOME="$D" "$BROWSER" --user-data-dir="$D/profile" \
  --incognito \
  --proxy-server="$PROXY" \
  --proxy-bypass-list="<-loopback>" \
  --no-first-run --no-default-browser-check \
  --disable-background-networking --disable-component-update --disable-sync \
  "${1:-about:blank}"

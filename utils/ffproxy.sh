#!/usr/bin/env bash
set -euo pipefail

HOST="${HOST:-127.0.0.1}"
PORT="${PORT:-8080}"
CERT_URL="${CERT_URL:-http://$HOST:$PORT/ca.pem}"

P="$(mktemp -d "$HOME/ffproxy.XXXXXX")"
trap 'rm -rf -- "$P"' EXIT

cat > "$P/user.js" <<EOF
// Proxy, with no direct fallback
user_pref("network.proxy.type", 1);
user_pref("network.proxy.http", "$HOST");
user_pref("network.proxy.http_port", $PORT);
user_pref("network.proxy.ssl", "$HOST");
user_pref("network.proxy.ssl_port", $PORT);
user_pref("network.proxy.no_proxies_on", "");
user_pref("network.proxy.allow_hijacking_localhost", true);
user_pref("network.proxy.failover_direct", false);
user_pref("network.proxy.allow_bypass", false);
user_pref("network.trr.mode", 5);

// No history
user_pref("browser.privatebrowsing.autostart", true);
user_pref("browser.cache.disk.enable", false);
user_pref("browser.sessionstore.resume_from_crash", false);

// Blank start page and new tabs
user_pref("browser.startup.page", 0);
user_pref("browser.startup.homepage", "about:blank");
user_pref("browser.startup.homepage_override.mstone", "ignore");
user_pref("startup.homepage_welcome_url", "");
user_pref("browser.newtabpage.enabled", false);
user_pref("browser.newtab.preload", false);
user_pref("browser.aboutwelcome.enabled", false);
user_pref("browser.preonboarding.enabled", false);
user_pref("browser.topsites.contile.enabled", false);

// Connectivity checks and speculative requests
user_pref("network.captive-portal-service.enabled", false);
user_pref("network.connectivity-service.enabled", false);
user_pref("network.http.speculative-parallel-limit", 0);
user_pref("network.prefetch-next", false);
user_pref("network.dns.disablePrefetch", true);
user_pref("browser.urlbar.speculativeConnect.enabled", false);
user_pref("browser.search.suggest.enabled", false);
user_pref("browser.search.update", false);

// Telemetry and experiments
user_pref("datareporting.policy.dataSubmissionEnabled", false);
user_pref("datareporting.healthreport.uploadEnabled", false);
user_pref("toolkit.telemetry.enabled", false);
user_pref("toolkit.telemetry.unified", false);
user_pref("toolkit.telemetry.server", "");
user_pref("app.normandy.enabled", false);
user_pref("app.shield.optoutstudies.enabled", false);
user_pref("messaging-system.rsexperimentloader.enabled", false);

// Remote settings, region, push, accounts
user_pref("services.settings.server", "data:,");
user_pref("browser.region.update.enabled", false);
user_pref("browser.region.network.url", "");
user_pref("dom.push.connection.enabled", false);
user_pref("identity.fxaccounts.enabled", false);

// Updates
user_pref("app.update.auto", false);
user_pref("extensions.update.enabled", false);
user_pref("extensions.getAddons.cache.enabled", false);
user_pref("extensions.systemAddon.update.enabled", false);
user_pref("media.gmp-manager.updateEnabled", false);
user_pref("media.gmp-manager.url", "data:text/plain,");

// Safe Browsing, tracking lists, OCSP
user_pref("browser.safebrowsing.malware.enabled", false);
user_pref("browser.safebrowsing.phishing.enabled", false);
user_pref("browser.safebrowsing.blockedURIs.enabled", false);
user_pref("browser.safebrowsing.downloads.enabled", false);
user_pref("browser.safebrowsing.downloads.remote.enabled", false);
user_pref("browser.safebrowsing.provider.mozilla.updateURL", "");
user_pref("browser.safebrowsing.provider.google4.updateURL", "");
user_pref("browser.safebrowsing.provider.google5.updateURL", "");
user_pref("security.OCSP.enabled", 0);

// Lighter
user_pref("dom.ipc.processCount", 2);
user_pref("toolkit.cosmeticAnimations.enabled", false);
user_pref("browser.toolbars.bookmarks.visibility", "never");
EOF

curl -fsS --noproxy '*' "$CERT_URL" -o "$P/ca.pem"
certutil -N -d "sql:$P" --empty-password
certutil -A -a -n "Proxy CA" -t "C,," -i "$P/ca.pem" -d "sql:$P"

# Lets release builds honor the services.settings.server override
export MOZ_REMOTE_SETTINGS_DEVTOOLS=1

firefox --name ffproxy --class ffproxy --new-instance --profile "$P" "${1:-about:blank}"

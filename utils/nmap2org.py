#!/usr/bin/env python3
"""
nmap2org.py - Convert nmap normal output (-oN) into an Org-mode report.

Ports are grouped by service, then by product/version, with NSE findings
merged per group (e.g. "Anonymous FTP login [1514, 1530]" or "[all]").

Usage:
    nmap2org.py scan.nmap                 # print report to stdout
    nmap2org.py scan.nmap -o report.org   # write to file
    nmap2org.py a.nmap b.nmap             # merge several scans
    cat scan.nmap | nmap2org.py -
    nmap2org.py scan.nmap --sort name     # sort groups alphabetically
    nmap2org.py scan.nmap -n "10.144.170.7 - Cypher"   # custom top heading
    nmap2org.py scan.nmap -w 100          # wrap at 100 cols (0 = no wrap)
"""
import argparse
import html
import re
import sys
import textwrap
from collections import OrderedDict, defaultdict

PORT_RE = re.compile(r"^(\d+)/(tcp|udp)\s+(\S+)\s+(\S+)\s*(.*)$")
SCRIPT_HDR_RE = re.compile(r"^\|_?\s?([\w.-]+):\s?(.*)$")
SF_START_RE = re.compile(r"^SF-Port(\d+)-(TCP|UDP):(.*)$")
SF_PROBE_RE = re.compile(r'%r\((\w+),[0-9A-Fa-f]+,"((?:[^"\\]|\\.)*)"\)')
HEX_ESC_RE = re.compile(r"(?:\\x[0-9A-Fa-f]{2})+")

UNIDENTIFIED = "unidentified"
SERVICE_ALIASES = {
    "https-alt": "http", "http-alt": "http", "http-proxy": "http", "https": "http",
    "ssl/http": "http", "ssl/https": "http", "ssl/http-alt": "http",
    "submission": "smtp", "smtps": "smtp", "pop3s": "pop3", "imaps": "imap",
}
HOSTNAME_RE = re.compile(
    r"(?<![\w.-])[a-z][a-z0-9-]*(?:\.[a-z0-9-]+)*\.(?:local|lan|internal|corp|intra|home|htb|thm)\b", re.I)


def normalize_version(v):
    v = v.strip()
    # drop "(protocol 2.0)" / "(Ubuntu Linux; protocol 2.0)"
    v = re.sub(r"\s*\((?:[^()]*;\s*)?protocol [\d.]+\)", "", v)
    # "nginx/1.25.3" -> "nginx 1.25.3"
    if re.fullmatch(r"[\w.-]+/[\d.]+\w*", v):
        v = v.replace("/", " ", 1)
    return v.strip()


# --------------------------------------------------------------------------
# helpers
# --------------------------------------------------------------------------
def decode_hex_escapes(s):
    """Turn literal '\\xE2\\x80\\x94' sequences into real UTF-8 text."""
    def repl(m):
        raw = bytes(int(h, 16) for h in re.findall(r"\\x([0-9A-Fa-f]{2})", m.group(0)))
        return raw.decode("utf-8", errors="replace")
    return html.unescape(HEX_ESC_RE.sub(repl, s))


def decode_sf_string(s):
    """Decode an nmap service fingerprint string ("\\x20", "\\r\\n", "\\." ...)."""
    out = bytearray()
    i = 0
    while i < len(s):
        c = s[i]
        if c == "\\" and i + 1 < len(s):
            n = s[i + 1]
            if n == "x" and i + 3 < len(s):
                out.append(int(s[i + 2:i + 4], 16))
                i += 4
                continue
            out += {"r": b"\r", "n": b"\n", "t": b"\t", "0": b"\0"}.get(n, n.encode())
            i += 2
            continue
        out += c.encode("utf-8")
        i += 1
    return out.decode("utf-8", errors="replace")


def item(text, width, indent=3):
    """Format an Org list item, wrapping continuation lines under the text."""
    lead = " " * indent + "- "
    if not width or len(lead + text) <= width:
        return lead + text
    # align continuation lines after the label ("Ports: ", "Title: " ...)
    m = re.match(r"^[\w .-]{1,20}?: ", text)
    hang = " " * (len(lead) + (len(m.group(0)) if m else 0))
    return textwrap.fill(text, width=width, initial_indent=lead,
                         subsequent_indent=hang, break_long_words=False,
                         break_on_hyphens=False)


def fmt_ports(ports, group_ports):
    if set(ports) == set(group_ports):
        return "[all]"
    return "[" + ", ".join(str(p) for p in sorted(ports)) + "]"


# --------------------------------------------------------------------------
# parsing
# --------------------------------------------------------------------------
class Port:
    def __init__(self, num, proto, state, service, version):
        self.num = num
        self.proto = proto
        self.state = state
        self.service = service
        self.version = version
        self.scripts = OrderedDict()   # script name -> list of lines
        self.probes = OrderedDict()    # probe name -> decoded response


def parse(text):
    ports = OrderedDict()
    info = {"hosts": [], "os": [], "targets": []}
    cur = None
    cur_script = None
    sf_port = None
    sf_buf = {}

    for line in text.splitlines():
        line = line.rstrip("\n")

        if line.startswith("Nmap scan report for "):
            info["targets"].append(line[len("Nmap scan report for "):].strip())
            continue

        m = PORT_RE.match(line)
        if m:
            num = int(m.group(1))
            cur = Port(num, m.group(2), m.group(3), m.group(4), m.group(5).strip())
            ports[(num, m.group(2))] = cur
            cur_script = None
            continue

        if line.startswith("|") and cur is not None:
            hm = SCRIPT_HDR_RE.match(line)
            # A header is "| name: ..." / "|_name: ..." with no deep indentation
            if hm and not line.startswith("|  "):
                cur_script = hm.group(1)
                cur.scripts.setdefault(cur_script, [])
                if hm.group(2).strip():
                    cur.scripts[cur_script].append(hm.group(2).strip())
            elif cur_script:
                cur.scripts[cur_script].append(line.lstrip("|_ ").rstrip())
            continue

        sm = SF_START_RE.match(line)
        if sm:
            sf_port = int(sm.group(1))
            sf_buf[sf_port] = sm.group(3)
            continue
        if line.startswith("SF:") and sf_port is not None:
            sf_buf[sf_port] += line[3:]
            continue

        if line.startswith("Service Info:"):
            for part in line[len("Service Info:"):].split(";"):
                k, _, v = part.partition(":")
                k = k.strip().lower()
                vals = [x.strip() for x in v.split(",") if x.strip()]
                if k in ("host", "hosts"):
                    info["hosts"] += vals
                elif k in ("os", "oss"):
                    info["os"] += vals
            continue

        if not line.startswith("|"):
            cur_script = None

    for p in ports.values():
        blob = " ".join(" ".join(v) for v in p.scripts.values())
        info["hosts"] += [h.lower() for h in HOSTNAME_RE.findall(blob)]

    # attach decoded fingerprint probes
    for pnum, blob in sf_buf.items():
        for p in ports.values():
            if p.num == pnum:
                for pm in SF_PROBE_RE.finditer(blob):
                    p.probes[pm.group(1)] = decode_sf_string(pm.group(2))
                    info["hosts"] += [h.lower() for h in HOSTNAME_RE.findall(p.probes[pm.group(1)])]
    return ports, info


# --------------------------------------------------------------------------
# classification
# --------------------------------------------------------------------------
def first_line(s):
    for ln in s.splitlines():
        if ln.strip():
            return ln.strip()
    return ""


def classify(p):
    """Return (service, version, extra_findings) for a port."""
    svc = SERVICE_ALIASES.get(p.service.rstrip("?"), p.service.rstrip("?"))
    ver = normalize_version(p.version)
    extra = []

    # fix truncated versions like "Sendmail 8." / "Exim smtpd 4." using script text
    if ver.endswith("."):
        blob = " ".join(" ".join(v) for v in p.scripts.values())
        prod = ver.split()[0]
        m = re.search(re.escape(prod) + r"[\w ]*?(\d+(?:\.\d+)+)", blob)
        if m:
            ver = ver[: -len(ver.split()[-1])] + m.group(1)

    if ver:
        return svc, ver, extra

    # no version: try to identify from fingerprint data
    probes = p.probes
    if not probes and "fingerprint-strings" in p.scripts:
        # fallback: rebuild probes from the fingerprint-strings script output
        cur = None
        for ln in p.scripts["fingerprint-strings"]:
            if ln.endswith(":") and " " not in ln.strip(": ") or re.match(r"^[\w, ]+:$", ln):
                cur = ln.rstrip(":")
                probes[cur] = ""
            elif cur:
                probes[cur] += ln + "\n"

    all_resp = "\n".join(probes.values())

    # HTTP?
    if re.search(r"HTTP/1\.[01] \d{3}", all_resp):
        sm = re.search(r"^Server:\s*(.+?)\s*$", all_resp, re.M)
        server = sm.group(1).replace("/", " ", 1) if sm else ""
        tm = re.search(r"<title>(.*?)</title>", all_resp, re.S | re.I)
        if tm:
            extra.append("Title: " + re.sub(r"\s+", " ", tm.group(1)).strip())
        return "http", server or "(no version)", extra

    banner = ""
    for key in ("NULL", "GenericLines", "Help", "GetRequest"):
        for name, resp in probes.items():
            if key in name.split(",") or name == key:
                banner = first_line(resp)
                break
        if banner:
            break
    if not banner and probes:
        banner = first_line(next(iter(probes.values())))
    if banner:
        same = [first_line(r) for r in probes.values() if first_line(r)[:4] == banner[:4]]
        banner = max(same + [banner], key=len)

    if banner:
        if banner.startswith("220") and "SMTP" in banner.upper():
            m = re.match(r"220[ -](\S+)\s+ESMTP\s*(.*)", banner)
            name = f"{m.group(2) or 'ESMTP'} ESMTP ({m.group(1)})" if m else banner
            return "smtp", name, extra
        if banner.startswith("220"):
            text = re.sub(r"^220[ -]", "", banner).rstrip(". ")
            text = re.sub(r"\s+ready$", "", text)
            if svc not in ("ftp",):
                text += f' — "{p.service}"'
            return "ftp", text, extra
        if banner.startswith("+OK"):
            return "pop3", f'"{banner}"', extra
        if banner.startswith("* OK"):
            return "imap", f'"{banner}"', extra
        if banner.startswith("SSH-"):
            return "ssh", banner, extra

    if svc in ("ssh", "ftp", "http", "smtp", "pop3", "imap", "redis") and not p.service.endswith("?"):
        return svc, "(no version)", extra

    return UNIDENTIFIED, p.service, extra


def findings_for(p):
    """Extract human-readable findings from NSE script output."""
    out = []
    s = p.scripts

    if "ftp-anon" in s:
        out.append("Anonymous FTP login")
        files = []
        for ln in s["ftp-anon"]:
            m = re.match(r"^([d-])[rwxsStT-]{9}\s+.*\s(\S+)$", ln)
            if m:
                files.append(m.group(2) + ("/" if m.group(1) == "d" else ""))
        if files:
            out.append("Files: " + ", ".join(sorted(files, key=lambda f: (f.endswith("/"), f))))

    if "ftp-syst" in s:
        for ln in s["ftp-syst"]:
            m = re.search(r"Connected to:\s*(\S+)", ln)
            if m and re.match(r"^(10\.|172\.(1[6-9]|2\d|3[01])\.|192\.168\.)", m.group(1)):
                out.append(f"Internal IP leak: {m.group(1)}")

    if "http-title" in s and s["http-title"]:
        t = decode_hex_escapes(s["http-title"][0])
        if t.startswith("Site doesn't have a title"):
            m = re.search(r"\((application/json)", t)
            if m:
                out.append("Returns application/json (API)")
        else:
            out.append("Title: " + t)

    if "http-robots.txt" in s:
        entries = [ln for ln in s["http-robots.txt"] if ln.startswith("/")]
        if entries:
            out.append("robots.txt: " + " ".join(entries))

    if "http-cookie-flags" in s:
        cookies, cur = [], None
        for ln in s["http-cookie-flags"]:
            m = re.match(r"^(\S+):$", ln)
            if m and not ln.startswith("/"):
                cur = m.group(1)
            elif "httponly flag not set" in ln and cur:
                cookies.append(f"{cur} without HttpOnly")
            elif "secure flag not set" in ln and cur:
                cookies.append(f"{cur} without Secure")
        out += cookies

    if "http-git" in s:
        lines = s["http-git"]
        if "Remotes:" in lines:
            idx = lines.index("Remotes:")
            for r in lines[idx + 1:]:
                if r:
                    out.append(f"Exposed .git — remote: {r}")
        else:
            out.append("Exposed .git")

    if "http-open-proxy" in s:
        out.append("Possible open proxy")

    if "smtp-commands" in s or "smtp-enum-users" in s:
        blob = " ".join(s.get("smtp-commands", []))
        if re.search(r"\bVRFY\b", blob):
            out.append("VRFY enabled (user enumeration)")
        if "smtp-open-relay" in s and any("open relay" in x.lower() for x in s["smtp-open-relay"]):
            out.append("Open relay")

    for name in s:
        if name.startswith(("ssl-heartbleed", "smb-vuln", "vulners")) or name.endswith("-vuln"):
            if any("VULNERABLE" in x for x in s[name]):
                out.append(f"{name}: VULNERABLE")

    return out


# --------------------------------------------------------------------------
# report
# --------------------------------------------------------------------------
def build(ports, info, sort_by="count", include_closed=False, name="Nmap", width=80):
    services = defaultdict(lambda: defaultdict(list))   # svc -> ver -> [port]
    findings = defaultdict(lambda: defaultdict(lambda: OrderedDict()))  # svc -> ver -> finding -> set(ports)
    unidentified = []

    for p in ports.values():
        if not include_closed and not p.state.startswith("open"):
            continue
        svc, ver, extra = classify(p)
        if svc == UNIDENTIFIED:
            unidentified.append(p)
            continue
        services[svc][ver].append(p.num)
        for f in extra + findings_for(p):
            findings[svc][ver].setdefault(f, set()).add(p.num)

    for svc, versions in services.items():
        for ver in [v for v in versions if v.endswith(".")]:
            full = [v for v in versions if v != ver and v.startswith(ver)]
            if len(full) == 1:
                versions[full[0]] += versions.pop(ver)
                for f, fp in findings[svc].pop(ver, {}).items():
                    findings[svc][full[0]].setdefault(f, set()).update(fp)

    def count_key(items, count):
        if sort_by == "name":
            return sorted(items, key=lambda x: x[0].lower())
        return sorted(items, key=lambda x: (-count(x), x[0].lower()))

    lines = [f"* {name}"]

    for svc, versions in count_key(services.items(), lambda x: sum(len(v) for v in x[1].values())):
        total = sum(len(v) for v in versions.values())
        lines.append(f"** {svc} ({total})")
        for ver, plist in count_key(versions.items(), lambda x: len(x[1])):
            plist = sorted(set(plist))
            lines.append(f"*** {decode_hex_escapes(ver)} ({len(plist)})")
            lines.append(item("Ports: " + ", ".join(str(x) for x in plist), width))
            for f, fports in findings[svc][ver].items():
                if len(plist) == 1:
                    lines.append(item(f, width))
                else:
                    lines.append(item(f"{f} {fmt_ports(fports, plist)}", width))
        lines.append("")

    if unidentified:
        lines.append(f"** {UNIDENTIFIED} ({len(unidentified)})")
        for p in sorted(unidentified, key=lambda x: x.num):
            lines.append(item(f"{p.num:<5} {p.service}", width))
        lines.append("")

    if info["hosts"] or info["os"]:
        lines.append("** hosts / info")
        if info["hosts"]:
            lines.append(item("Hostnames: " + ", ".join(dict.fromkeys(info["hosts"])), width))
        if info["os"]:
            lines.append(item("OS: " + " / ".join(dict.fromkeys(info["os"])), width))
        lines.append("")

    return "\n".join(lines)


ap = argparse.ArgumentParser(description="Convert nmap -oN output to an Org-mode report.")
ap.add_argument("files", nargs="+", help="nmap normal-output files ('-' for stdin)")
ap.add_argument("-o", "--output", help="write report to this file (default: stdout)")
ap.add_argument("--sort", choices=["count", "name"], default="count",
                help="sort services/versions by port count (default) or by name")
ap.add_argument("-n", "--name", default="Nmap",
                help="top-level Org heading (default: Nmap)")
ap.add_argument("-w", "--width", type=int, default=80,
                help="max line length for list items, 0 = no wrapping (default: 80)")
ap.add_argument("--all-states", action="store_true",
                help="include non-open ports (filtered, closed)")
args = ap.parse_args()

text = ""
for f in args.files:
    if f == "-":
        text += sys.stdin.read() + "\n"
    else:
        with open(f, encoding="utf-8", errors="replace") as fh:
            text += fh.read() + "\n"

ports, info = parse(text)
report = build(ports, info, args.sort, args.all_states, args.name, args.width)

if args.output:
    with open(args.output, "w", encoding="utf-8") as fh:
        fh.write(report + "\n")
else:
    print(report)

set -euo pipefail

python3 - "$@" <<'PY'
import sys, imaplib, email, os, socket
from email.header import decode_header, make_header

host = os.environ.get("MAIL_IMAP_HOST", "")
user = os.environ.get("MAIL_USER", "")
pw = os.environ.get("MAIL_PASSWORD", "")
port = int(os.environ.get("MAIL_PORT", "993") or "993")

if not host or not user or not pw:
    print("config mail mancante (MAIL_IMAP_HOST/MAIL_USER/MAIL_PASSWORD)", file=sys.stderr)
    sys.exit(1)

cmd = sys.argv[1] if len(sys.argv) > 1 else "list"
args = sys.argv[2:]

def dec(s):
    try:
        return str(make_header(decode_header(s or "")))
    except Exception:
        return s or ""

socket.setdefaulttimeout(30)
try:
    M = imaplib.IMAP4_SSL(host, port)
    M.login(user, pw)
except Exception as e:
    print("errore IMAP:", e, file=sys.stderr)
    sys.exit(1)

def show_hdr(uid, data):
    raw = data[0][1] if data and isinstance(data[0], tuple) else b""
    msg = email.message_from_bytes(raw)
    print("\t".join((uid, msg.get("Date", ""), dec(msg.get("From")), dec(msg.get("Subject")))))

try:
    if cmd == "folders":
        typ, boxes = M.list()
        for b in boxes or []:
            print(b.decode(errors="replace"))
    elif cmd == "list":
        n = int(args[0]) if args else 10
        M.select("INBOX", readonly=True)
        typ, data = M.uid("search", None, "ALL")
        uids = (data[0].split() if data and data[0] else [])[-n:]
        for u in reversed(uids):
            typ, d = M.uid("fetch", u, "(BODY.PEEK[HEADER.FIELDS (FROM SUBJECT DATE)])")
            show_hdr(u.decode(), d)
    elif cmd == "search":
        if not args:
            print("query mancante", file=sys.stderr)
            sys.exit(1)
        q = " ".join(args).replace("\\", "\\\\").replace('"', '\\"')
        M.select("INBOX", readonly=True)
        typ, data = M.uid("search", None, "TEXT", f'"{q}"')
        uids = (data[0].split() if data and data[0] else [])[-20:]
        for u in reversed(uids):
            typ, d = M.uid("fetch", u, "(BODY.PEEK[HEADER.FIELDS (FROM SUBJECT DATE)])")
            show_hdr(u.decode(), d)
    elif cmd in ("read", "show"):
        if not args:
            print("uid mancante", file=sys.stderr)
            sys.exit(1)
        M.select("INBOX", readonly=True)
        typ, d = M.uid("fetch", args[0], "(BODY.PEEK[])")
        raw = d[0][1] if d and isinstance(d[0], tuple) else b""
        msg = email.message_from_bytes(raw)
        print("From:", dec(msg.get("From")))
        print("Subject:", dec(msg.get("Subject")))
        print("Date:", msg.get("Date", ""))
        print()
        body = ""
        if msg.is_multipart():
            for part in msg.walk():
                if part.get_content_type() == "text/plain" and "attachment" not in (part.get("Content-Disposition") or ""):
                    payload = part.get_payload(decode=True) or b""
                    body += payload.decode(part.get_content_charset() or "utf-8", errors="replace")
            if not body:
                for part in msg.walk():
                    if part.get_content_type() == "text/html":
                        payload = part.get_payload(decode=True) or b""
                        body = payload.decode(part.get_content_charset() or "utf-8", errors="replace")
                        break
        else:
            payload = msg.get_payload(decode=True) or b""
            body = payload.decode(msg.get_content_charset() or "utf-8", errors="replace")
        print(body[:6000])
    else:
        print("uso: homelab-mail {folders|list [N]|search <query>|read <uid>}", file=sys.stderr)
        sys.exit(1)
finally:
    try:
        M.logout()
    except Exception:
        pass
PY

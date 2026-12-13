#!/usr/bin/env python3
"""Print Heike's unread Amazon share mails as JSON lines: id, date, title, link, note."""
import email
import email.policy
import json
import re
import subprocess
import sys

ENV = "/run/agenix/splid.env"


def env():
    out = {}
    with open(ENV) as f:
        for line in f:
            m = re.match(r'\s*([A-Z_]+)=(.*)', line)
            if m:
                out[m[1]] = m[2].strip().strip('"')
    return out


def himalaya(*args):
    r = subprocess.run(["himalaya", *args], capture_output=True)
    if r.returncode:
        # with --json the error text arrives on stdout
        sys.exit(f"himalaya {args[1]} failed ({r.returncode}): {(r.stdout + r.stderr).decode()}")
    return r.stdout


def main():
    e = env()
    # Amazon's share subjects: "Dies auf Amazon anschauen" (product), "Dieses Angebot auf Amazon anschauen" (deal)
    # himalaya parses the query itself: it must be ONE argument, the phrase in inner quotes
    q = f'from {e["HEIKE_EMAIL"]} and subject "auf Amazon anschauen" and not flag seen order by date asc'
    found = json.loads(himalaya("--json", "envelope", "search", "-s", "100", q))
    for env_ in found["envelopes"]:
        # --raw, not --json: the parsed JSON is ~all header noise; read leaves the mail unread without --seen
        raw = himalaya("message", "read", "--raw", env_["id"])
        part = email.message_from_bytes(raw, policy=email.policy.default).get_body(("plain",))
        body = part.get_content().strip() if part else ""
        link = re.search(r'https://\S*amzn\S+|https://\S*amazon\.\S+', body)
        row = {"id": env_["id"], "date": env_["date"]}
        if not link:
            print(json.dumps(row | {"error": "no amazon link", "body": body}, ensure_ascii=False), flush=True)
            continue
        title = " ".join(body[:link.start()].split()).rstrip(" |").removeprefix("Angebot: ")
        note = " ".join(body[link.end():].split())
        print(json.dumps(row | {"title": title, "link": link[0], "note": note}, ensure_ascii=False), flush=True)


if __name__ == "__main__":
    sys.exit(main())

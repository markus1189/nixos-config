#!/usr/bin/env python3
"""Read and write a Splid group via its Parse backend.

Class-level `find` is denied for this client; reads go through the app's own
cloud function `findObjects` (needs `minDate` as a Parse Date, returns at most
100 rows newest-updated first, pages with `skip`). Single rows: GET by objectId.
Edits and deletes never mutate a row: the app writes a new row with the same
GlobalId (deletes carry isDeleted), so the newest row per GlobalId is the truth.
"""
import argparse
import json
import os
import re
import sys
import urllib.error
import urllib.request
import uuid
from datetime import datetime, timezone
from decimal import Decimal

ENV = os.environ.get("SPLID_ENV", "/run/agenix/splid.env")
EPOCH = {"__type": "Date", "iso": "2000-01-01T00:00:00.000Z"}


def load_env():
    out = {}
    with open(ENV) as f:
        for line in f:
            m = re.match(r'\s*([A-Z_]+)=(.*)', line)
            if m:
                out[m[1]] = m[2].strip().strip('"')
    return out


E = load_env()
GROUP = None
MEMBERS = {}  # lowercased name -> GlobalId, filled by load_members()
NAMES = {}


def latest(rows):
    out = {}
    for x in rows:
        g = x["GlobalId"]
        if g not in out or x["updatedAt"] > out[g]["updatedAt"]:
            out[g] = x
    return [x for x in out.values() if not x.get("isDeleted")]


def load_members():
    for p in latest(find("Person")):
        MEMBERS[p["name"].lower()] = p["GlobalId"]
        NAMES[p["GlobalId"]] = p["name"].lower()
    if not MEMBERS:
        sys.exit(f"group {GROUP!r} has no members: wrong --group?")


def member(name):
    try:
        return MEMBERS[name.lower()]
    except KeyError:
        sys.exit(f"no member {name!r} in group; members: {', '.join(sorted(MEMBERS))}")


def request(path, body=None, method=None):
    headers = {
        "X-Parse-Application-Id": E["SPLID_PARSE_APP_ID"],
        "X-Parse-Client-Key": E["SPLID_PARSE_CLIENT_KEY"],
        "X-Parse-Installation-Id": E["SPLID_INSTALLATION_ID"],
        "X-Parse-App-Build-Version": E["SPLID_APP_BUILD_VERSION"],
        "X-Parse-App-Display-Version": E["SPLID_APP_DISPLAY_VERSION"],
        "X-Parse-OS-Version": E["SPLID_OS_VERSION"],
        "User-Agent": E["SPLID_USER_AGENT"],
        "Content-Type": "application/json",
    }
    req = urllib.request.Request(
        E["SPLID_PARSE_URL"].rstrip("/") + path,
        data=None if body is None else json.dumps(body).encode(),
        method=method or ("GET" if body is None else "POST"),
        headers=headers,
    )
    try:
        with urllib.request.urlopen(req, timeout=60) as r:
            return r.status, json.load(r)
    except urllib.error.HTTPError as x:
        sys.exit(f"HTTP {x.code} on {path}: {x.read().decode()[:300]}")


def find(cls, newest_page=False):
    rows, skip = [], 0
    while True:
        _, r = request("/functions/findObjects",
                       {"className": cls, "group": GROUP, "minDate": EPOCH, "skip": skip})
        page = r["result"]["results"]
        rows += page
        skip += len(page)
        if newest_page or len(page) < 100:
            return rows


def live_entries():
    return latest(find("Entry"))


def day(x):
    if "iso" in x.get("date", {}):
        return x["date"]["iso"][:10]
    return x.get("createdLocallyDate") or x["createdGlobally"]["iso"][:10]


def summarize(x):
    amount = sum(i["AM"] for i in x["items"])
    debtors = sorted({NAMES.get(d, d) for i in x["items"] for d in i["P"]["P"]})
    return {"id": x["objectId"], "date": day(x), "kind": "payment" if x["isPayment"] else "expense",
            "title": x.get("title", ""), "amount": round(amount, 2),
            "payer": NAMES.get(x["primaryPayer"], x["primaryPayer"]), "for": debtors}


def balances(entries):
    bal = {n: Decimal(0) for n in MEMBERS}
    for x in entries:
        payer = NAMES.get(x["primaryPayer"], x["primaryPayer"])
        for i in x["items"]:
            am = Decimal(str(i["AM"]))
            bal[payer] = bal.get(payer, Decimal(0)) + am
            total = sum(Decimal(str(s)) for s in i["P"]["P"].values())
            for d, s in i["P"]["P"].items():
                n = NAMES.get(d, d)
                bal[n] = bal.get(n, Decimal(0)) - am * Decimal(str(s)) / total
    return {n: float(round(v, 2)) for n, v in bal.items()}


def cmd_members(a):
    print(json.dumps(sorted(MEMBERS), ensure_ascii=False))


def cmd_balance(a):
    print(json.dumps({"balance": balances(live_entries()),
                      "note": "positive = is owed money, negative = owes"}, ensure_ascii=False))


def cmd_list(a):
    rows = sorted((summarize(x) for x in live_entries()), key=lambda r: r["date"], reverse=True)
    if a.grep:
        rows = [r for r in rows if re.search(a.grep, r["title"], re.I)]
    for r in rows[:a.limit]:
        print(json.dumps(r, ensure_ascii=False))


def cmd_show(a):
    _, x = request(f"/classes/Entry/{a.id}")
    if x["group"]["objectId"] != GROUP:
        sys.exit(f"entry {a.id} belongs to another group")
    print(json.dumps(summarize(x), ensure_ascii=False))


def cmd_add(a):
    if not re.fullmatch(r"\d+(\.\d{1,2})?", a.amount) or Decimal(a.amount) <= 0:
        sys.exit(f"invalid amount {a.amount!r}: want e.g. 63.94")
    title = a.title.strip()
    if not title or len(title) > 100 or any(ord(c) < 32 for c in title):
        sys.exit("invalid title: non-empty, <=100 chars, no control characters")
    debtors = [member(d) for d in a.debtors]
    if len(set(debtors)) != len(debtors):
        sys.exit("duplicate --for member")
    share = 1 / len(a.debtors)
    body = {
        "date": {"__op": "Delete"},
        "UpdateInstallationID": str(uuid.uuid4()),
        "secondaryPayers": {"__op": "Delete"},
        "primaryPayer": member(a.payer),
        "UpdateID": str(uuid.uuid4()),
        "title": title,
        "GlobalId": str(uuid.uuid4()),
        "isPayment": a.payment,
        "category": {"__op": "Delete"},
        "items": [{"P": {"P": {d: share for d in debtors}, "PT": 0}, "AM": float(a.amount)}],
        "currencyCode": "EUR",
        "createdGlobally": {"__type": "Date",
                            "iso": datetime.now(timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")},
        "group": {"__type": "Pointer", "className": "_User", "objectId": GROUP},
    }
    rows = find("Entry")
    before = balances(latest(rows))
    if not a.yes:
        print(json.dumps({"dry_run": True, "would_post": summarize({**body, "objectId": None}),
                          "balance_before": before}, ensure_ascii=False))
        return
    try:
        _, r = request("/classes/Entry", body)
    except OSError as x:
        sys.exit(f"no answer to the post ({x}): it may be booked. Check `list` before posting again")
    _, back = request(f"/classes/Entry/{r['objectId']}")
    print(json.dumps({"posted": summarize(back), "balance_before": before,
                      # a full fetch takes 15 s at 1,850 rows; the new entry is on the first page
                      "balance_after": balances(latest(rows + find("Entry", newest_page=True)))}, ensure_ascii=False))


def main():
    ap = argparse.ArgumentParser(description="Splid group: members, balance, list, show, add (dry run unless --yes). "
                                 "Members are named as in the group, case-insensitive.")
    ap.add_argument("--group", default=os.environ.get("SPLID_GROUP") or E.get("SPLID_GROUP_ID"),
                    help=f"group objectId (default: $SPLID_GROUP, else SPLID_GROUP_ID in {ENV})")
    sub = ap.add_subparsers(required=True)
    sub.add_parser("members", help="member names of the group").set_defaults(fn=cmd_members)
    sub.add_parser("balance", help="net balance per member").set_defaults(fn=cmd_balance)
    p = sub.add_parser("list", help="live entries, newest first, one JSON line each")
    p.add_argument("--grep", help="regex on title (case-insensitive)")
    p.add_argument("--limit", type=int, default=20)
    p.set_defaults(fn=cmd_list)
    p = sub.add_parser("show", help="one entry by objectId")
    p.add_argument("id")
    p.set_defaults(fn=cmd_show)
    p = sub.add_parser("add", help="add an expense; prints a dry run unless --yes")
    p.add_argument("--title", required=True)
    p.add_argument("--amount", required=True)
    p.add_argument("--payer", required=True, metavar="NAME")
    p.add_argument("--for", dest="debtors", required=True, nargs="+", metavar="NAME",
                   help="split equally among these")
    p.add_argument("--payment", action="store_true", help="a settle-up transfer, not an expense")
    p.add_argument("--yes", action="store_true", help="really post; the entry is visible to all members at once")
    p.set_defaults(fn=cmd_add)
    a = ap.parse_args()
    if not a.group:
        sys.exit(f"no group: pass --group, set $SPLID_GROUP or put SPLID_GROUP_ID in {ENV}")
    global GROUP
    GROUP = a.group
    load_members()
    a.fn(a)


if __name__ == "__main__":
    main()

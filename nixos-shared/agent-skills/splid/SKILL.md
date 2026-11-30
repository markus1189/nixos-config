---
name: splid
description: "Reads and books entries in a Splid group (shared expenses app): members, balance (who owes whom), recent or searched entries, one entry by id, and new expenses, refunds or settle-up payments. Use when the user or another skill mentions Splid, asks who owes whom in a shared group, wants an expense, refund or payment booked or checked, or asks whether a booking landed."
---

# splid

`./scripts/splid.py` needs the group's objectId via `--group` or `$SPLID_GROUP`.
The caller (user or another skill) supplies it; never guess one. Members are
looked up per group and named as in the app, case-insensitive. Every
subcommand prints JSON.

```bash
./scripts/splid.py --group ID members
./scripts/splid.py --group ID balance            # positive = is owed
./scripts/splid.py --group ID list --grep amazon --limit 10
./scripts/splid.py --group ID show <objectId>
./scripts/splid.py --group ID add --title "…" --amount 12.34 --payer anna --for ben
```

`add` is a dry run unless `--yes`. Show the dry run and post with `--yes` only
after an explicit yes to it: the entry is visible to every member at once. With
`--yes` it reads the entry back and prints the balance before and after; report
both.

- `--for` several names splits equally; `--payment` books a settle-up transfer
  (payer = who sent the money).
- A refund reverses its purchase: the original debtor is payer, the original
  payer is `--for`.
- Editing and deleting are not supported: send the user to the app.

**Script Execution:** Always invoke scripts by absolute path: resolve
`./scripts/` against this SKILL.md's directory. All scripts use Nix shebangs,
so no dependency installation is needed.

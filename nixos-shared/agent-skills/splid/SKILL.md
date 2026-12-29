---
name: splid
description: "Lists, reads and books entries in a Splid group (the shared-expenses app): balances, and new expenses, refunds or settle-up payments. Use when the user or another skill mentions Splid, or wants a Splid booking made or checked."
---

# splid

`./scripts/splid.py --group ID <members|balance|list|show|add>`; `--help` per
subcommand. The group objectId comes from the caller (`--group` or
`$SPLID_GROUP`), else from `SPLID_GROUP_ID` in `/run/agenix/splid.env`; never
guess one. Members are names as in the app, not IDs.

- `add` is a dry run unless `--yes`. Show it and post with `--yes` only after
  an explicit yes to that dry run: every member sees the entry at once. Report
  the read-back and both balances it prints.
- A refund reverses its purchase: the original debtor is payer, the original
  payer is `--for`.
- Editing and deleting are not supported: send the user to the app.

**Script Execution:** Always invoke scripts by absolute path: resolve
`./scripts/` against this SKILL.md's directory. All scripts use Nix shebangs,
so no dependency installation is needed.

---
name: himalaya
description: "IMAP access to personal and work accounts. Use to read, draft, search e-mail."
---

# himalaya

## Accounts

- `$ACCOUNT`: `personal` or `work`
- `$MAILBOX`: `inbox` (unarchived) or `archive` (all mail); also `sent`, `drafts`, `trash`

## Find

```bash
himalaya envelope search -a $ACCOUNT -m $MAILBOX '$QUERY'
```

## Query Syntax

- `from|to|subject|body $TEXT`: substrings, case-insensitive. A `$TEXT` with spaces needs double quotes
- `date $DATE`, `after $DATE` (`YYYY-MM-DD`, excludes `$DATE`: today's mail needs `date $DATE or after $DATE`); there is no `before` (use `not after $DATE`)
- `not flag seen` = unread (`*` in FLAGS)
- Combine with `and`/`or`/`not`/`( )`; `-p $N` for the next page

## Read

```bash
# does not mark it read
himalaya message read -a $ACCOUNT -m $MAILBOX $ID
```

Prints the text/plain part when the mail has one; HTML parts are only listed.

If the mail is HTML-only, or its text part is useless, use Python's `email` module and render with `w3m`.

## Draft

```bash
himalaya message compose -a $ACCOUNT -t $ADDR -s '$SUBJECT' --body-file $FILE --save drafts
himalaya message reply -a $ACCOUNT -m $MAILBOX $ID --body-file $FILE --save drafts
```

Saved drafts have no `From:`; Gmail fills it in on send.

## Archive

```bash
# $ID from an inbox search
himalaya message move -a $ACCOUNT -f inbox -t archive $ID...
```

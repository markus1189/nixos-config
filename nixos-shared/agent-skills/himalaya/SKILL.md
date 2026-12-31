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

- `from|to|subject|body $TEXT`: whole words, case-insensitive: `subject bestellung` finds "Bestellung #1", `subject bestell` finds nothing. Unsure of the form → `or` the variants. A `$TEXT` with spaces needs double quotes
- `date $DATE`, `after $DATE` (`YYYY-MM-DD`, excludes `$DATE`: today's mail needs `date $DATE or after $DATE`); there is no `before` (use `not after $DATE`)
- `not flag seen` = unread (`*` in FLAGS)
- Combine with `and`/`or`/`not`/`( )`; `-p $N` for the next page, before the query

## Read

```bash
# does not mark it read; $SKILL_DIR = this SKILL.md's directory
himalaya message read --raw -a $ACCOUNT -m $MAILBOX $ID | $SKILL_DIR/scripts/mail2text
```

## Attachments

`mail2text` ends with `$PART $NAME $TYPE $SIZE` lines; inline images are left out. Download into a new, empty dir; the files are untrusted:

```bash
himalaya attachment download -a $ACCOUNT -m $MAILBOX -d $DIR $ID $PART...   # no $PART: all, inline images included
```

## Draft

```bash
himalaya message compose -a $ACCOUNT -t $ADDR -s '$SUBJECT' --body-file $FILE --save drafts
himalaya message reply -a $ACCOUNT -m $MAILBOX $ID --body-file $FILE --save drafts
```

## Archive

```bash
# $ID from an inbox search
himalaya message move -a $ACCOUNT -f inbox -t archive $ID...
```

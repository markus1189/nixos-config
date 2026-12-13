---
name: heike-amazon
description: "Lists Heike's unread Amazon share mails, checks a basket screenshot against them, books the total in Splid and archives the mails. Invoked only by the user via /heike-amazon."
disable-model-invocation: true
---

# heike-amazon

`./scripts/fetch.py` reads `/run/agenix/splid.env` (mail filter) and queries
the default Himalaya account's inbox. Invoke it by absolute path, resolved
against this SKILL.md's directory.

## 1. List the links

```bash
./scripts/fetch.py
```

One JSON line per unread inbox mail matching the filter: `id`, `date`, `title`,
`link`, `note`. Show a table (date, item, link, note); mark notes 🟠: they
carry quantity, size and colour wishes. A line with `error` has no Amazon link:
show its body. Keep the `id`s for step 4.

## 2. Check the basket

The user pastes a basket screenshot. Per table row compare item, quantity and
any size/colour from the note; flag missing and extra items. Sum line prices
(unit price × quantity) and show step 3's dry-run in the same reply.

🔴 **Shipping and delivery-date gotcha**: the basket subtotal excludes
delivery. A line showing `€X delivery` instead of `FREE delivery` adds to what
gets charged and can arrive weeks later. Put it at the top of the reply, above
the comparison table: item, delivery cost, delivery date, and both totals
(subtotal, subtotal + delivery). Show a dry-run for each total and ask which
one to post.

## 3. Book in Splid

Group: `SPLID_GROUP_ID` in `/run/agenix/splid.env`.

Title: `Amazon (<short item list>)`, a few German words per item with `2×` for
quantities, so the entry is recognisable later, e.g.
`Amazon (Herbstdeko, Hausschuhe, 2× Kalender, Holzringe, Sticker)`.

- Default: Markus paid, for Heike. 50/50 only on request.
- Refund of such a purchase: Heike paid, for Markus, title
  `Amazon Erstattung (<items>)`.

## 4. Archive the mails

After the Splid entry is posted, ask, then:

```bash
himalaya message move --to archive <id> <id> …
```

Verify with a second `./scripts/fetch.py`: no lines. The mails stay unread in
All Mail; the move alone takes them out of step 1's filter.

"""Raw RFC 5322 on stdin -> headers plus readable body.

The HTML part wins when there is one: text parts of newsletters are often
just a "view in browser" link, while inscriptis renders layout tables well.
"""
import email
import email.policy
import sys

import inscriptis

msg = email.message_from_binary_file(
    sys.stdin.buffer, policy=email.policy.default
)
for name in ("From", "To", "Cc", "Date", "Subject"):
    if msg[name]:
        print(f"{name}: {msg[name]}")
print()

body = msg.get_body(("html", "plain"))
if body is None:
    sys.exit("no text or html part")
text = body.get_content()
if body.get_content_subtype() == "html":
    text = inscriptis.get_text(text)
lines = [line.strip() for line in text.splitlines() if line.strip()]
print("\n".join(lines))

# The id is the part's 1-based position in walk() order, which is what
# `himalaya attachment download` takes.
attachment_ids = {id(p): n for n, p in enumerate(msg.walk(), 1)}
attachments = [p for p in msg.iter_attachments() if p.get_filename()]
if attachments:
    print("\nAttachments (id name type size):")
    for p in attachments:
        size = len(p.get_payload(decode=True) or b"")
        print(
            f"  {attachment_ids[id(p)]} {p.get_filename()}"
            f" {p.get_content_type()} {size / 1024:.0f} KiB"
        )

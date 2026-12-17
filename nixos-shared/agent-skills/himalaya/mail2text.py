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

attachments = [
    p.get_filename() for p in msg.iter_attachments() if p.get_filename()
]
if attachments:
    print("\nAttachments: " + ", ".join(attachments))

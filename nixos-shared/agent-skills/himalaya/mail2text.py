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

# The id is the part's 1-based depth-first position, which is what
# `himalaya attachment download` takes. Unlike walk(), himalaya counts a
# forwarded mail (message/rfc822) as one part and doesn't descend into it,
# so walk() ids of every later part are off by the forwarded mail's parts.
attachment_ids = {}


def number(part):
    attachment_ids[id(part)] = len(attachment_ids) + 1
    if part.get_content_maintype() == "multipart":
        for sub in part.iter_parts():
            number(sub)


number(msg)
# A forwarded mail (message/rfc822) usually has no filename, but
# himalaya lists and downloads it like any other attachment.
attachments = [
    p
    for p in msg.iter_attachments()
    if p.get_filename() or p.get_content_type() == "message/rfc822"
]
if attachments:
    print("\nAttachments (id name type size):")
    for p in attachments:
        if p.get_content_type() == "message/rfc822":
            inner = p.get_content()
            name = p.get_filename() or f'"{inner["Subject"]}"'
            size = len(inner.as_bytes())
        else:
            name = p.get_filename()
            size = len(p.get_payload(decode=True) or b"")
        print(
            f"  {attachment_ids[id(p)]} {name}"
            f" {p.get_content_type()} {size / 1024:.0f} KiB"
        )

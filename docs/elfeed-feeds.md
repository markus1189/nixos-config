# Elfeed RSS Feeds

Feeds configured in `nixos-shared/packages/emacs/emacs-config.el`. ALWAYS verify feed doesn't already exist before adding.

**Feed Types and Patterns:**
```bash
# Search for feed sections
rg ":subreddit" nixos-shared/packages/emacs/emacs-config.el     # Reddit
rg ":channelId" nixos-shared/packages/emacs/emacs-config.el     # YouTube
rg ":owner.*:repo" nixos-shared/packages/emacs/emacs-config.el  # GitHub
rg ":id" nixos-shared/packages/emacs/emacs-config.el            # Newsletters
```

**Feed Formats (add alphabetically within each section):**
```elisp
;; Reddit
(:subreddit "name" :threshold 70 :tags (tag1))

;; YouTube (get channel ID: yt-dlp --print "%(channel_id)s" --playlist-end 1 "URL")
(:channelId "UCxxx" :title "Name" :tags (tag1))

;; GitHub releases
(:owner "user" :repo "name" :tags (github))

;; Regular RSS
("https://example.com/feed.xml" tag1 tag2)

;; Kill The Newsletter
(:id "newsletter-id" :title "Name" :tags (newsletter))
```

**Commit format**: `elfeed: add [type] [name]` (e.g., `elfeed: add r/programming`, `elfeed: add youtube TechChannel`)

**Common tags**: `programming`, `llm`, `sport`, `electronics`, `news`, `hackernews`, `github`, `newsletter`, `youtube`, `reddit`

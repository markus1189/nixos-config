---
name: phone-tunnel
description: "Opens a temporary end-to-end encrypted SSH path from Termux on the user's phone to this host's sshd through a serveo private alias, for unlocking gpg/pass or running sudo while away from the desk, then closes it. Invoked only by the user via /phone-tunnel."
disable-model-invocation: true
---

# phone-tunnel

The `phone-tunnel` script (nixos-config `nixos-shared/packages/scripts/phone-tunnel.sh`) runs
`ssh -R <alias>:4241:localhost:4241 serveo.net` in tmux. serveo forwards bytes only; the inner
SSH runs from Termux straight to this host's sshd. Background and evidence:
`~/Stuff/2026-10/19-p1/phone-shell-e2e-tunnels.md`.

## Invariants

- **E2E holds only because the phone pins this host's key** (`StrictHostKeyChecking yes` in the
  Termux config). Never tell the user to accept a host-key prompt or work around a
  "REMOTE HOST IDENTIFICATION HAS CHANGED" warning: stop and investigate.
- **No SSH-terminating relays**: upterm (`server/sshstock.go:278/392` terminates and re-dials
  SSH), tmate (same design), sshx (server ships the JS holding the key). Tailscale is excluded
  by the user.
- Open it only for this request, never longer than asked; a longer limit needs the user's word.

## Session

For a gpg unlock, first test what is locked; rc 0 → don't open the tunnel. Not with `keyinfo`:
it shows the signing key as uncached even while signing works.
```bash
echo test | gpg --pinentry-mode error --clearsign >/dev/null                             # signing
gpg --pinentry-mode error -d ~/.password-store/api/pocketcasts/user.gpg >/dev/null       # pass
```

1. `phone-tunnel start [LIMIT]` (default `10m`, timeout(1) syntax). Prints `open: <alias>:4241`
   and sends a Telegram notice. Tell the user it is open and until when.
2. Run `phone-tunnel wait` in the background. The tunnel closes itself when the first session
   through it ends (the phone's shortcut exits ssh), at the limit, or on `phone-tunnel stop`;
   `wait` then prints `closed: <reason>`, a `sudo:` line (commands run in the phone's login
   session) and a `gpg:` line (keys cached since `start`). Report the three as they are; don't
   ask the user to say "done".
3. `sudo: none` or `gpg: no change` is not a failure.
   Closing keeps a cached key (gpg-agent's TTLs expire it).

Without the shortcut, the user runs in Termux (`$HOST`: the `Host` from `termux-config`):
```bash
ssh -t $HOST 'gpg --pinentry-mode loopback -d ~/.password-store/api/pocketcasts/user.gpg >/dev/null && echo unlocked'
```
It unlocks signing too. Without loopback the prompt can open on the desktop instead.

## Trouble

- `start` fails with no forwarding confirmation: it prints the log. `remote port forwarding
  failed` for the alias once followed a stuck connection and lasted 5+ min while other aliases
  worked → `rm ~/.local/state/phone-tunnel/alias`, `start` again, and give the user the new
  `HostName` (`phone-tunnel alias`).
- New phone or host: `phone-tunnel termux-config` prints the block to paste into Termux. Paste
  `ssh-keygen` separately (its prompt eats the next pasted line). The phone's public key goes
  into `nixos-shared/ssh.nix` with `from="127.0.0.1,::1"`, so it only works through a tunnel;
  needs a rebuild.

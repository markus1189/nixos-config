# Agents documentation for nixos-configuration

WARNING: this repo is public

## Hosts

p1 and p1g8 are laptops and share `laptop/laptop.nix`.

| Host | Deployed by | User | Purpose |
|------|-------------|------|---------|
| `p1/` | nightly `system.autoUpgrade` from GitHub (hostname `nixos-p1`) | markus | Old ThinkPad P1, always-on agent runner |
| `p1g8/` | `nh os switch` (Markus) | markus | ThinkPad P1 Gen 8 (daily driver) |
| `nuc/` | nightly `system.autoUpgrade` from GitHub | mediacenter | Home server |

p1's hostname is `nixos-p1`; its flake attr, `my.hostTag` and ssh alias are `p1`, with
`nixos-p1` aliased in `flake.nix`. For labels, paths and messages (`~/Stuff`
dirs, digests) use `config.my.hostTag`; `networking.hostName` is right only
where the real hostname is meant (syncthing device names, git signing keys,
the wireguard default).

**Update model for p1 and nuc** (`nixos-shared/auto-upgrade.nix`): they
rebuild nightly from `github:markus1189/nixos-config#<host>` with the
committed `flake.lock`, so a push to master is a deploy. Markus pushes;
agents commit and never push. An unpushed `nh os switch` on p1 is reverted
by the next run.

## Where things live

| Path | Read first |
|---|---|
| `nixos-shared/syncthing.nix`, `stuff-patterns.nix` (GUI edits get reverted) | [docs/syncthing.md](docs/syncthing.md) |
| `nixos-shared/packages/scripts/` (`myScripts`) | its `CLAUDE.md` |
| `nixos-shared/home-manager/stuff/` (`~/Stuff`, digest timers) | its `AGENTS.md` |
| `nixos-shared/home-manager/scheduled-agents/` (nightly `claude --bg` on p1; companions `../claude-remote-control/`, `../claude-login-check/`) | `mkAgent` in `default.nix` |
| `nixos-shared/packages/friction-digest/` (Haskell) | `test/` (golden files) |
| `nixos-shared/agent-skills/` (`nix build .#agentSkills.<name>`; bats in `tests/` → `*-bats` checks) | `skill-creator` skill |
| `nixos-shared/home-manager/claude-code/` (Claude Code settings, hooks, permissions) | `settings` in `default.nix` |
| `nixos-shared/claude/` (hook scripts, statusline, mods, commands; `global-agent-instructions.md` feeds every harness) | `hooks/*.bats` |
| `nixos-shared/home-manager/pi-agent/` | its `AGENTS.md` |
| model slugs anywhere | [docs/model-inventory.md](docs/model-inventory.md); update it in the same commit; vet new Requesty models per `pi-agent/ADD_MODEL.md` |
| Emacs package build breaks after an overlay update | [docs/emacs-overlay.md](docs/emacs-overlay.md) |
| Elfeed feeds | [docs/elfeed-feeds.md](docs/elfeed-feeds.md) |
| Elfeed scoring (`elfeed.score` is edited in place by Emacs; measure every rule change with `elfeed-score-eval.py` before and after) | [docs/elfeed-score.md](docs/elfeed-score.md) |
| what a change did to a closure | [docs/derivation-diffing.md](docs/derivation-diffing.md) |

Flake inputs reach modules as `inputs` (`specialArgs` / `extraSpecialArgs`,
set up in `flake.nix` / `nixos-shared/flake-base.nix`); use `inputs.<name>`
as a source path, `.shortRev` / `.lastModifiedDate` for version strings.
Overlays: `nixos-shared/shared-overlays.nix` (a function of `inputs`);
flake-level ones (emacs-overlay, masterPkgs) in `flake-base.nix`.

Packages go in `nixos-shared/common-packages.nix` (all hosts),
`laptop/programs.nix` (laptops), a host's `home.nix` (user), or
`nixos-shared/packages/` (custom).

## Secrets

All secrets are **agenix** runtime secrets, decrypted to `/run/agenix/*` at
boot: files in `secrets/*.age`, recipient rules in `secrets/agenix-rules.nix`,
shared declarations in `nixos-shared/runtime-secrets.nix` plus per-module
`age.secrets`. Nothing secret is embedded in the nix store. Edit **from
inside `secrets/`** with the bare basename: `cd secrets && agenix -e <f>.age`;
the rules are keyed by basename and looked up relative to the cwd.

Without a TTY, `agenix -e` ignores `$EDITOR` and encrypts stdin, so empty
stdin silently writes an empty secret: `agenix -e <f>.age < plaintext`.
Decrypting needs Markus's key passphrase; instead check that the `.age` file
is the plaintext's size larger than an empty encryption to the same recipients.

## Building

`nh` (all hosts, `nixos-shared/common-programs.nix`) is the rebuild front
end. On the laptops `NH_FLAKE` is this checkout, so it works from any
directory; nuc points it at the GitHub flake. `-H` picks the
`nixosConfigurations` attr, defaulting to `$(hostname)`.

**Building is unprivileged; only switching needs sudo.** Agents build freely
and never activate: `nh os switch` is Markus's to run.

```bash
nh os build              # this host; ends in a closure diff vs. the running system
nh os build -H nuc       # another host: a build check only, its diff is against THIS machine
```

`nh os build` output is dense with ANSI escapes and has contained NUL bytes,
which make `rg`/`grep` stop at `binary file matches` and hide the exit
status (not reproduced with nh 4.5). Capture it and read back:

```bash
log=$(mktemp); nh os build > "$log" 2>&1; echo $?
```

A fetch that times out may be the WireGuard tunnel (all unmarked traffic
goes through `wg-nyc`; elpa.gnu.org drops it at times). Stop the build first,
since it holds the output path's lock, then fetch around the tunnel and add
the file. `--add-fixed` only lands on the expected path if the hash matches:

```bash
curl -fsSL --interface wlp0s20f3 -o NAME URL
nix hash file --sri NAME   # must equal: nix derivation show DRV | jq -r '.derivations[].outputs.out.hash'
nix-store --add-fixed sha256 NAME
```

## Checking

Only **git-tracked** files exist for flake evaluation: `git add` new files
first.

```bash
# Print a generated home-manager file without building. home.file is keyed
# by module-chosen names (claude-keybindings), so match on target
nix eval --raw .#nixosConfigurations.p1g8.config.home-manager.users.markus.home.file \
  --apply 'f: builtins.readFile (builtins.head (builtins.filter
    (v: v.target == ".claude/keybindings.json") (builtins.attrValues f))).source'

# Most of `nix flake check` is evaluating the hosts; build one check directly
nix flake check
nix build --no-link .#checks.x86_64-linux.<check>   # list: nix eval .#checks.x86_64-linux --apply builtins.attrNames
nix log <drv>                                         # on failure: per-test output
```

Run bats suites **only** through their check. Plain `bats FILE` lacks
bats-support/bats-assert and runs a different bash than the sandbox, so its
pass/fail does not match.

`nix build .#myScripts.<name>` matches the host-installed script, except
scripts that bake in `my.hostTag` (`stuffToday` and those wrapping it):
the flake output has none, so `stuffToday` exits "built without hostTag".

Offline option reference, matching the pinned version: `man
configuration.nix`, `man home-configuration.nix`.

**Pre-commit**: entering the repo (direnv `use_flake`, or `nix develop`)
installs `.git/hooks/pre-commit`, running this flake's statix (`statix.toml`)
and deadnix (`--no-lambda-pattern-names`, see the comment on
`checks.deadnix`) on commits touching `.nix` files. gitleaks runs separately
as the global `hook.gitleaks`; the repo hook refuses to commit without it.

## Conventions

`<scope>: <imperative summary>`, where scope is the component that changed.
The scope is **what changed, not who changed it**: `claude-code:` means the
claude-code package changed, not that an agent made the commit.

Commit directly to `master`; no feature branches unless asked.

The global `python3` is `nixos-shared/python-env.nix`; no pip. Emacs packages
go in `nixos-shared/packages/emacs/default.nix` plus a `use-package` block in
`emacs-config.el`; sources are `epkgs.melpaPackages`, `epkgs.elpaPackages`, `epkgs`.

## Autorandr profiles

Needs the displays attached, so Markus does steps 1–2: `autorandr --save
temp_profile`, `autorandr --fingerprint`. Then in `<host>/home.nix`,
`programs.autorandr.profiles`:
- **Fingerprint**: only connected displays, exact EDID (no `"DP-1" = "*"`)
- **CRTC assignments**: copy exact values from `~/.config/autorandr/temp_profile/config`
- **Unused ports**: explicitly `enable = false`

Afterwards: `autorandr --remove temp_profile`.

## New hosts

Besides the usual host dir and `mkHost` entry in `flake.nix`: an agenix
recipient in `secrets/agenix-rules.nix` and `secrets/wg-nyc-<my.wgProfile>.age` (defaults to the hostname)
(`nixos-shared/wireguard.nix`).

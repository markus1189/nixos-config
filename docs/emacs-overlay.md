# emacs-overlay: when an Emacs package build breaks

`nixos-shared/flake-base.nix` applies
[nix-community/emacs-overlay](https://github.com/nix-community/emacs-overlay),
pinned via `flake.lock`. It replaces `emacs.pkgs` with a newer MELPA snapshot,
so Emacs package versions come from the overlay, not base nixpkgs.

| Symptom | Cause | Fix |
|---|---|---|
| `"marked as broken, refusing to evaluate"` | overlay's MELPA JSON has an `error` field for this version | `meta = { broken = false; }` |
| `"variable $src should point to the source"` | overlay has a new MELPA version without a sha256 yet | `fetchzip` pinned to the last good commit |

## Fix pattern

In `nixos-shared/packages/emacs/default.nix` (add `fetchzip` to the function
args), and build from the overridden set: `emacsPackages.withPackages`
instead of `emacs.pkgs.withPackages`. `overrideScope`, not `overrideAttrs` on
the list item, so dependents get the fixed version too.

```nix
emacsPackages = emacs.pkgs.overrideScope (self: super: {
  somepackage = super.somepackage.overrideAttrs (_: {
    src = fetchzip {
      url = "https://github.com/owner/repo/archive/<last-good-commit>.tar.gz";
      sha256 = "<sha256-from-overlay-json>";
    };
    meta = { broken = false; };
  });
});
```

Last full example: commit `60472847` (flycheck pin), removed in `0fcc2404`.
Remove the workaround once the overlay's JSON catches up.

## Finding the last good sha256

From overlay snapshots already in the store:

```bash
ls /nix/store/*-source/repos/melpa/recipes-archive-melpa.json \
  | xargs nix run nixpkgs#jq -- -r \
      --arg p "somepackage" \
      '.[] | select(.ename==$p) | [(.unstable.version|join(".")), .unstable.sha256, .unstable.commit] | @tsv' \
  2>/dev/null | sort -ru | head
```

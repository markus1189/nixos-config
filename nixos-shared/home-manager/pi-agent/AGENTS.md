# Pi Agent Config module

Website of the coding agent: https://github.com/badlogic/pi-mono/tree/main/packages/coding-agent#readme

Documentation: https://github.com/badlogic/pi-mono/tree/main/packages/coding-agent#readme

## Adding a new extension

1. Place the `.ts` file in `extensions/`
2. Register it in `default.nix` under `staticEntries` (between `# START EXTENSIONS` and `# END EXTENSIONS`):
   ```nix
   "pi-agent-extension-<name>" = {
     target = ".pi/agent/extensions/<name>.ts";
     source = ./extensions/<name>.ts;
   };
   ```

## Skills

Pi auto-discovers `~/.agents/skills/` (the harness-neutral location).
`default.nix` links each `agentSkills` derivation (`nixos-shared/agent-skills/`)
whose `harnesses` contains `"pi"` there; Claude Code gets the same store paths
in `~/.claude/skills`. No entry in `~/.pi/agent/settings.json` is needed, which
keeps that file fully pi-owned and writable at runtime.

Consequences:

- To keep a skill out of pi, set its `harnesses`.
- Skills installed by hand into `~/.claude/skills` are **not** visible to pi.
- Pi follows symlinks and de-duplicates by real path, so a skill reachable via
  several configured locations loads once without a collision warning.

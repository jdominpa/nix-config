# AGENTS.md

Dendritic NixOS / nix-darwin flake. See `README.md` for deployment and for how
to add a new host.

## Layout

Every file under `modules/` is a flake-parts module, auto-imported by
`import-tree`. There is no central list to update when adding a file.

- `modules/features/` — self-contained units: a program or service with its
  configuration (`emacs`, `niri`, `restic`). Every wrapper (`flake.wrappers.*`)
  is defined here. A feature stays here even when a `system/` module imports it,
  as `desktop` imports `niri` and `nix` imports `nh`.
- `modules/hosts/` — `alpha` (NixOS), `beta` (nix-darwin).
- `modules/users/` — one module per person (`jdominpa`), imported by the hosts
  they use. Each host sets `users.primaryUser`.
- `modules/system/` — `core` and `desktop`: the base machine, built from
  settings that are not programs (the nix daemon, boot, hardening, locale,
  users) and from the features they import.
- `modules/flake-parts/` — flake-level wiring (formatting, dev shell).
- `scripts/` — the shell scripts behind the longer `just` recipes, with shared
  helpers (`error`, `die`, `step`) in `lib.sh`.
- `docs/` — notes on what the code cannot express: `BACKUPS.md`, `SECRETS.md`,
  `OPERATIONS.md` and `WORKAROUNDS.md`. See "Documentation" below.

## Commands

- `just switch <host>` — rebuild and switch; the recipe is platform-gated, so
  the same invocation works on NixOS and darwin.
- `just check` — evaluate the flake and run its tests.
- `just fmt` — format the repo.
- `just update [inputs...]` — update flake inputs.
- `just install <host> <ip>` — install a NixOS host from another machine with
  nixos-anywhere (see `README.md`).

## Formatting

`treefmt` (nixfmt, deadnix, statix, shfmt) runs from a pre-commit hook, but it
**excludes `*.el` and `*.eld`**. Emacs Lisp is never auto-formatted — match the
style of the surrounding code by hand.

## Documentation

`docs/` holds notes on what the code cannot express: manual steps, recovery
procedures, useful commands and the current workarounds. What a setting does,
why, and its limits or gotchas go in a comment next to it in the code; do not
repeat them in the docs. **A code change that alters a procedure, a command or a
workaround the docs describe updates them in the same commit**, typed by the
code (`fix(restic): …`), so that one revert undoes both.

| If you change…                                                                         | Update                                                                   |
| -------------------------------------------------------------------------------------- | ------------------------------------------------------------------------ |
| `restic.nix`: backed-up paths, schedule, retention, monitoring, credentials            | `docs/BACKUPS.md`                                                        |
| `btrfs.nix` (btrbk, scrub)                                                             | `docs/BACKUPS.md`, local snapshots                                       |
| `secrets.nix`, a `sops.secrets` declaration, the `secrets` or `sops-nix` input         | `docs/SECRETS.md`                                                        |
| `secure-boot.nix`, `disko.nix`, the TPM enrolment, or anything the check commands read | `docs/OPERATIONS.md`                                                     |
| Adding or removing a workaround, a pinned input or a sandbox exception                 | `docs/WORKAROUNDS.md`: a row with a removal condition, or delete the row |

Rules for the docs:

- Each fact lives in one document. Link only where the reader needs to go next.
- Be brief: state the fact or the command, without background the reader does
  not need.
- `docs/BACKUPS.md` must never contain secrets (passwords, SSH keys, the monitor
  URL) or say where their recovery copies are kept. The paths the machines read
  them from are already in `restic.nix` and may be mentioned.
- A commit that only changes docs is `docs(scope): …` with the scope naming the
  document, for example `docs(backups): add the btrbk restore steps` or
  `docs(operations): add the keyslot check`.

## Commits

Conventional Commits: lowercase subject, scope naming the area touched,
identifiers in backticks.

```
feat(emacs): add `agent-shell` for llm integration with emacs
fix(darwin): assert homebrew is enabled in modules before using it
chore: update `flake.lock`
docs(security): note the login keyring limit
```

## Emacs configuration

Config sources live in `modules/features/emacs/config/`.

- **Changes require a rebuild, except under `just emacs-dev`.** The wrapper
  loads `early-init.el`, `init.el` and the modules from
  `+core-config-directory`, which points at a `/nix/store` copy, so editing a
  file in this repo has no effect on the installed Emacs until `just switch`.
  `just emacs-dev` runs the installed Emacs with `EMACS_CONFIG_DIRECTORY` set to
  this checkout, so edits to the files under `config/` apply on restart. Package
  changes, `nix.el` and the wrapper itself still need `just switch`.
- Naming conventions for Emacs Lisp symbols are documented at the top of
  `modules/features/emacs/config/init.el`. Follow them.
- `init.el` loads each module in `+core-module-list` with `load-file`. Modules
  are **not** byte-compiled, so `declare-function` forms are unnecessary.
- A new module file must be added to `+core-module-list`; it is not discovered
  automatically.
- Packages come from the `emacs-overlay` `epkgs` set in
  `modules/features/emacs/default.nix`. Anything not on ELPA/MELPA is built with
  `trivialBuild` from a flake input — see `math-delimiters` there for the
  pattern.

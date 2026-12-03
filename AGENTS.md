# AGENTS.md

Dendritic NixOS / nix-darwin flake. See `README.md` for deployment and for how
to add a new host.

## Layout

Every file under `modules/` is a flake-parts module, auto-imported by
`import-tree`. There is no central list to update when adding a file.

- `modules/features/` — per-program configuration (`emacs`, `niri`).
- `modules/hosts/` — `alpha` (NixOS), `beta` (nix-darwin).
- `modules/system/` — `core` and `desktop` system configuration.
- `modules/flake-parts/` — flake-level wiring (formatting, dev shell).
- `docs/` — design documentation: the security docs (`SECURITY.md`,
  `SANDBOXING.md`, `SECRETS.md`), `BACKUPS.md` and `WORKAROUNDS.md`. See "Documentation"
  below.

## Commands

- `just switch <host>` — rebuild and switch; the recipe is platform-gated, so
  the same invocation works on NixOS and darwin.
- `just check` — evaluate the flake and run its tests.
- `just fmt` — format the repo.
- `just update [inputs...]` — update flake inputs.

## Formatting

`treefmt` (nixfmt, deadnix, statix, shfmt) runs from a pre-commit hook, but it
**excludes `*.el` and `*.eld`**. Emacs Lisp is never auto-formatted — match the
style of the surrounding code by hand.

## Documentation

`docs/` records intent: what the configuration protects and why, its limits, and
what the code cannot express (manual steps, recovery procedures). Settings are
documented by the comments next to them in the code; do not repeat them in the
docs. **A code change that alters the intent, a limit or a procedure the docs
describe updates them in the same commit.**

Check the table below before committing. The code and the docs that describe it
are one commit, typed by the code (`fix(hardening): …`), so that one revert
undoes both and no commit leaves the docs out of step with the configuration.
Do not postpone the docs update to "later".

| If you change…                                                                | Update                                  |
| ----------------------------------------------------------------------------- | --------------------------------------- |
| `modules/system/core/hardening.nix` (sysctls, kernel parameters, modprobe)    | Its comments; `docs/SECURITY.md` only where it states the intent or a limit |
| Firewall or any service that opens a port or listens                          | `docs/SECURITY.md`, network exposure    |
| `secure-boot.nix`, `disko.nix`, the boot loader, fwupd, TPM or lockdown       | `docs/SECURITY.md`, architecture / boot |
| `nix.nix`, flake inputs that run with privileges, binary caches               | `docs/SECURITY.md`, Nix and supply chain row |
| `restic.nix`: backed-up paths, schedule, retention, monitoring, credentials   | `docs/BACKUPS.md`, and the summary in `docs/SECURITY.md` |
| `btrfs.nix` (btrbk, scrub)                                                   | `docs/BACKUPS.md`, local snapshots      |
| `secrets.nix`, a `sops.secrets` declaration, the `secrets` or `sops-nix` input | `docs/SECRETS.md`, and the `docs/SECURITY.md` Nix and supply chain row |
| `ssh.nix`, sudo, users and groups, login manager, screen lock                 | `docs/SECURITY.md`, architecture        |
| `modules/system/desktop/nixpak/` (the shared sandbox policy, the Wayland helper) | `docs/SANDBOXING.md`, shared boundaries and Wayland |
| A sandboxed app (`security.nixpak.apps.*`): paths, portals, D-Bus, network, sockets | `docs/SANDBOXING.md`, its table and section, plus limits |
| Sandboxing a new app, or dropping the sandbox of one                          | `docs/SANDBOXING.md` and the app list in `docs/SECURITY.md` |
| Adding or removing a workaround, a pinned input or a sandbox exception        | `docs/WORKAROUNDS.md`: a row with a removal condition, or delete the row |

Rules for the docs:

- Each fact lives in one document: backups in `BACKUPS.md`, secrets in
  `SECRETS.md`, sandboxes in `SANDBOXING.md`, workarounds in `WORKAROUNDS.md`.
  `SECURITY.md` is the overview: it summarises and links, it does not repeat
  their details. Link only where the reader needs to go next.
- Be brief: state the fact and its limit, without background the reader does
  not need.
- Describe the configuration, not observed state: never write that a control is
  active or verified. A document that overstates the protection is worse than
  none.
- State limits next to the control, not only the benefits: in `SECURITY.md`
  the "Limitation" column of the architecture table.
- When a control is removed or reverted, delete or rewrite its text and record
  why in the relevant "Not sandboxed" section or "Limitation" cell; do not leave
  stale claims.
- `docs/BACKUPS.md` must never contain secrets (passwords, SSH keys, the monitor
  URL) or say where their recovery copies are kept. The paths the machines read
  them from are already in `restic.nix` and may be mentioned.
- A commit that only changes docs is `docs(scope): …` with the scope naming the
  document or area, for example `docs(security): note the login keyring limit`,
  `docs(sandboxing): describe the localsend sandbox` or
  `docs(backups): add the btrbk restore steps`.

## Commits

Conventional Commits: lowercase subject, scope naming the area touched,
identifiers in backticks.

    feat(emacs): add `agent-shell` for llm integration with emacs
    fix(darwin): assert homebrew is enabled in modules before using it
    chore: update `flake.lock`
    docs(security): note the login keyring limit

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

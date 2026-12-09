#
# Variables
#

flake_root := justfile_directory()

# The installed `nh` is the configured wrapper. On a machine that does not have
# it yet, run the same wrapper from this flake.
nix_cmd := 'nix --extra-experimental-features "nix-command flakes"'
nh := if `command -v nh || true` != "" { "nh" } else { nix_cmd + " run " + quote(flake_root + "#nh") + " --" }

#
#  Common commands (suitable for all machines)
#

[private]
default:
    @just --list

[private]
check-untracked-files:
    #!/usr/bin/env bash
    set -euo pipefail
    # Run `mapfile` in this shell, not a subshell, so `files` survives the pipe
    shopt -s lastpipe
    git ls-files --others --exclude-standard "{{ flake_root }}/modules" | mapfile -t files
    red= reset=
    if [[ -t 2 && -z ${NO_COLOR:-} && ${TERM:-} != "dumb" ]]; then
        red=$'\e[31;1m' reset=$'\e[0m'
    fi
    if (( ${#files[@]} > 0 )); then
        echo "${red}error:${reset} untracked files under 'modules/' are not part of the flake:" >&2
        printf '         %s\n' "${files[@]}" >&2
        printf -v quoted '%q ' "${files[@]}"
        echo "       run 'git add -N ${quoted% }' to add them" >&2
        exit 1
    fi

# Update flake inputs (all of them if none are specified)
[group('nix')]
update *INPUTS:
    nix flake update --commit-lock-file {{ INPUTS }}

# List all generations of the system profile
[group('nix')]
history:
    nix profile history --profile /nix/var/nix/profiles/system

# Open a nix repl with the flake
[group('nix')]
repl:
    nix repl -f flake:nixpkgs

# Delete old generations and garbage collect the nix store, keeping at least the
# last 5 generations and anything from the last 7 days
[group('nix')]
gc:
    {{ nh }} clean all --keep 5 --keep-since 7d

# Check whether the flake evaluates.
[group('nix')]
check *FLAGS: check-untracked-files
    nix flake check --all-systems \
        --no-update-lock-file --no-write-lock-file \
        {{ FLAGS }}

# Format the nix files in this repo
[group('nix')]
fmt:
    nix fmt

# Run the installed Emacs with its configuration read from this checkout instead of the nix store
[group('emacs')]
emacs-dev *FLAGS:
    EMACS_CONFIG_DIRECTORY="{{ flake_root }}/modules/features/emacs/config/" \
        emacs {{ FLAGS }}

# Nix Store can contains corrupted entries if the nix store object has been
# modified unexpectedly. This command will verify all the store entries, and we
# need to fix the corrupted entries manually via `sudo nix store delete
# <store-path-1> <store-path-2> ...`
# Verify all the store entries
[group('nix')]
verify-store:
    nix store verify --all

# Repair Nix Store Objects
[group('nix')]
repair-store *paths:
    nix store repair {{ paths }}

#
#  NixOS Desktop related commands
#

# Rollback configuration
[group('NixOS')]
[linux]
rollback:
    {{ nh }} os rollback

# Rebuild and switch the specified NixOS configuration
[group('NixOS')]
[linux]
switch hostname=`hostname` *FLAGS: check-untracked-files
    {{ nh }} os switch {{ quote(flake_root) }} -H {{ hostname }} {{ FLAGS }}

#
#  Darwin related commands
#

# Rollback configuration
[group('Darwin')]
[macos]
rollback:
    darwin-rebuild --rollback

# Rebuild and switch the specified Darwin configuration
[group('Darwin')]
[macos]
switch hostname=`hostname` *FLAGS: check-untracked-files
    {{ nh }} darwin switch {{ quote(flake_root) }} -H {{ hostname }} {{ FLAGS }}

# Reset launchpad to force it to reindex Applications
[group('Darwin')]
[macos]
reset-launchpad:
    defaults write com.apple.dock ResetLaunchPad -bool true
    killall Dock

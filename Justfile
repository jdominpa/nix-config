#
# Variables
#

flake_root := justfile_directory()

#
#  Common commands (suitable for all machines)
#

[private]
default:
    @just --list

# Update flake inputs (all of them if none are specified)
[group('nix')]
update *INPUTS:
    nix flake update --commit-lock-file {{INPUTS}}

# List all generations of the system profile
[group('nix')]
history:
    nix profile history --profile /nix/var/nix/profiles/system

# Open a nix repl with the flake
[group('nix')]
repl:
    nix repl -f flake:nixpkgs

# Delete generations older than 7 days and garbage collect the nix store
[group('nix')]
gc:
    sudo nix-collect-garbage --delete-older-than 7d

# Check whether the flake evaluates.
[group('nix')]
check *FLAGS:
    nix flake check --all-systems \
        --no-update-lock-file --no-write-lock-file \
        {{FLAGS}}

# Format the nix files in this repo
[group('nix')]
fmt:
    nix fmt

# Run the installed Emacs with its configuration read from this checkout instead of the nix store
[group('emacs')]
emacs-dev *FLAGS:
    EMACS_CONFIG_DIRECTORY="{{flake_root}}/modules/features/emacs/config/" \
        emacs {{FLAGS}}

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
    nix store repair {{paths}}

#
#  NixOS Desktop related commands
#

# Evaluates as the user, whose SSH agent can fetch the private `secrets` input,
# and uses sudo only to activate.

# Rebuild and switch the specified NixOS configuration
[linux]
[group('NixOS')]
switch hostname=`hostname` *FLAGS:
    nixos-rebuild switch --sudo \
        --flake "{{flake_root}}#{{hostname}}" {{FLAGS}}

#
#  Darwin related commands
#

# Rollback configuration
[macos]
[group('Darwin')]
rollback:
    darwin-rebuild --rollback

# Rebuild and switch the specified Darwin configuration
[macos]
[group('Darwin')]
switch hostname=`hostname` *FLAGS:
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v darwin-rebuild 2>&1 >/dev/null; then
        sudo nix run nix-darwin/master#darwin-rebuild \
            --extra-experimental-features "nix-command flakes" \
            -- switch --flake "{{flake_root}}#{{hostname}}" {{FLAGS}}
    else
        sudo darwin-rebuild switch \
            --flake "{{flake_root}}#{{hostname}}" {{FLAGS}}
    fi

# Reset launchpad to force it to reindex Applications
[macos]
[group('Darwin')]
reset-launchpad:
    defaults write com.apple.dock ResetLaunchPad -bool true
    killall Dock

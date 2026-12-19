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
    @scripts/check-untracked-files.sh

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
#  NixOS related commands
#

# Install a NixOS host on a machine booted from the NixOS installer (see README.md)
[group('install')]
install host ip: check-untracked-files
    @scripts/install.sh {{ quote(host) }} {{ quote(ip) }}

# Run a VM shaped like alpha to rehearse the installation: `install`, nothing, or `reset` (see README.md)
[group('install')]
[linux]
vm mode="":
    @scripts/vm.sh {{ mode }}

# Rebuild and switch the specified NixOS configuration
[group('NixOS')]
[linux]
switch host=`hostname` *FLAGS: check-untracked-files
    {{ nh }} os switch {{ quote(flake_root) }} -H {{ host }} {{ FLAGS }}

# Rollback configuration
[group('NixOS')]
[linux]
rollback:
    {{ nh }} os rollback

#
#  Darwin related commands
#

# Rebuild and switch the specified Darwin configuration
[group('Darwin')]
[macos]
switch host=`hostname` *FLAGS: check-untracked-files
    {{ nh }} darwin switch {{ quote(flake_root) }} -H {{ host }} {{ FLAGS }}

# Rollback configuration
[group('Darwin')]
[macos]
rollback:
    darwin-rebuild --rollback

# Reset launchpad to force it to reindex Applications
[group('Darwin')]
[macos]
reset-launchpad:
    defaults write com.apple.dock ResetLaunchPad -bool true
    killall Dock

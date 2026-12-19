#!/usr/bin/env bash

# Install a NixOS host on a machine booted from the NixOS installer, running
# nixos-anywhere from this machine.

set -euo pipefail
# shellcheck source=scripts/lib.sh
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

(($# == 2)) || die "usage: $(basename "$0") <host> <ip>"
host=$1
target=root@$2
host_dir=$flake_root/modules/hosts/$host
[[ -d $host_dir ]] || die "no host directory '$host_dir'"
# Fails early if the host is not in the flake
user=$("${nix_cmd[@]}" eval --raw "$flake_root#nixosConfigurations.$host.config.users.primaryUser")

# Everything under `extra` is copied into the new system, owned by root
extra=$(mktemp -d)
trap 'rm -rf "$extra"' EXIT

# The boot files are signed during the installation, so the Secure Boot keys
# must be there first. `sbctl` only runs on Linux: create them on the installer
# and copy them back.
step "creating the Secure Boot keys"
ssh "$target" 'nix-shell -p sbctl --run "sbctl create-keys"'
ssh "$target" tar -C / -c var/lib/sbctl | tar -C "$extra" -xp

# The host's age key, so that the secrets are decrypted from the first boot.
# `age-keygen` creates it with mode 0600 whatever the umask, and prints its
# public key.
step "creating the age key of $host"
install -d -m 700 "$extra/var/lib/sops-nix"
"${nix_cmd[@]}" shell --inputs-from "$flake_root" nixpkgs#age \
    -c age-keygen -o "$extra/var/lib/sops-nix/key.txt"
echo "add this key to the host's file in nix-secrets and push the changes"
read -rp "press Enter to update the secrets input, Ctrl-C to abort "
"${nix_cmd[@]}" flake update --commit-lock-file --flake "$flake_root" secrets

while true; do
    read -rsp "LUKS passphrase: " p && echo
    read -rsp "LUKS passphrase again: " p2 && echo
    if [[ -z $p ]]; then
        error "the passphrase is empty, try again"
    elif [[ $p != "$p2" ]]; then
        error "the passphrases do not match, try again"
    else
        break
    fi
done
unset p2

# Formats every disk in `disko.nix` with the passphrase, which reaches the
# installer's RAM through a pipe and never touches a disk. Builds on the target
# unless `BUILD_ON=local` is used (faster on a Linux machine that already has
# most of the system). Stops before the reboot to set the user's password.
step "installing $host"
"${nix_cmd[@]}" run --inputs-from "$flake_root" nixpkgs#nixos-anywhere -- \
    --flake "$flake_root#$host" \
    --target-host "$target" \
    --build-on "${BUILD_ON:-remote}" \
    --phases kexec,disko,install \
    --generate-hardware-config nixos-generate-config "$host_dir/_hardware.nix" \
    --extra-files "$extra" \
    --disk-encryption-keys /tmp/disk.key <(printf %s "$p")
unset p

step "setting the password of $user"
ssh -t "$target" "nixos-enter --root /mnt -c 'passwd $user'"
step "rebooting"
# The connection drops while the machine reboots
ssh "$target" reboot || true
echo "installation finished! commit the changes to disko.nix and _hardware.nix, then enable Secure Boot (README.md)"

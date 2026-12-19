This repository contains the [Nix](https://nix.dev/) code that builds all my
systems:

1. **NixOS**: [niri](https://github.com/niri-wm/niri),
   [Noctalia](https://github.com/noctalia-dev/noctalia) shell.
2. **macOS**: [nix-darwin](https://github.com/nix-darwin/nix-darwin).

See [./docs](./docs/README.md) for the documentation index,
[./modules/hosts](./modules/hosts) for the host list, and
[./AGENTS.md](./AGENTS.md) for the repository conventions.

## Deployment

### NixOS

The installation runs from another machine (the _admin machine_) with
[nixos-anywhere](https://github.com/nix-community/nixos-anywhere). The admin
machine needs Nix, this repository and SSH access to `nix-secrets`.

These steps assume the host already exists in the flake (see
[How to add a new host](#how-to-add-a-new-host)).

#### 1. Boot the installer

Download the NixOS ISO image from the NixOS
[download page](https://nixos.org/download.html#nixos-iso) and create a bootable
USB drive following the instructions in
[Section 2.4.1 "Booting from a USB flash drive"](https://nixos.org/manual/nixos/stable/index.html#sec-booting-from-usb)
of the NixOS manual. Then, boot the machine from the USB drive.

Give root a temporary password, start SSH and note the machine's IP address:

```bash
sudo passwd root
sudo systemctl start sshd
ip -brief address
```

#### 2. Prepare the installation

The remaining steps run on the admin machine, in this repository. Copy your SSH
key to the installer:

```bash
ssh-copy-id root@<ip>
```

Identify the disks with `ssh root@<ip> ls -l /dev/disk/by-id/` and set each
`device` in the host's `disko.nix` to the disk's `/dev/disk/by-id/` path.

#### 3. Install NixOS

```bash
just install <hostname> <ip>
```

It creates the Secure Boot keys and the host's age key, and stops to let you
give the age key the host's file in `nix-secrets`, as described in
[SECRETS.md](docs/SECRETS.md#adding-a-new-host) for a new host or
[SECRETS.md](docs/SECRETS.md#a-host-is-lost-or-compromised) for a reinstall.
Then it asks for the LUKS passphrase, formats every disk in the host's
`disko.nix`, writes the host's `_hardware.nix`, installs, asks for the user's
password and reboots.

Commit and push the changes to `disko.nix` and `_hardware.nix`.

#### 4. Enable Secure Boot

Secure Boot is provided by
[lanzaboote](https://github.com/nix-community/lanzaboote), which the
`secure-boot` module sets up in place of plain systemd-boot. After step 3 the
boot files are signed, but the firmware does not know the keys yet.

1. Check that the boot files are signed. Only the kernel images under
   `/boot/EFI/nixos` are expected to be reported as not signed.

   ```bash
   sudo sbctl verify
   ```

2. Reboot into the firmware setup, enable Secure Boot and put it into Setup
   Mode.

   ```bash
   systemctl reboot --firmware-setup
   ```

3. Boot NixOS again and enroll the keys. `--microsoft` keeps the certificates of
   Microsoft next to them since the firmware of the graphics card is usually
   signed with those, and without them the machine may not boot anymore.

   ```bash
   sudo sbctl enroll-keys --microsoft
   ```

4. Reboot and check that Secure Boot is active. If it is not, enable it in the
   firmware setup. Some boards also need "OS Type" set to "Windows UEFI Mode".

   ```bash
   bootctl status | grep "Secure Boot" # Secure Boot: enabled (user)
   ```

5. Set an administrator password in the firmware setup, otherwise anyone at the
   keyboard can turn Secure Boot off again.

From here on every rebuild signs the new generation by itself.

#### 5. Enroll the TPM

Until a TPM2 keyslot is enrolled, both disks ask for the full passphrase at
boot. The keyslot is bound to PCR 7, which only takes its final value on the
first boot with Secure Boot on. So enroll it on each LUKS volume **after the
reboot** in step 4, once `bootctl status` reports `enabled (user)`, and not in
the same boot as `sbctl enroll-keys`:
[Re-enrolling the TPM](docs/OPERATIONS.md#re-enrolling-the-tpm).

### macOS

For first time deployment, install
[nix](https://nixos.org/download/#nix-install-macos) and
[homebrew](https://brew.sh) manually. Then proceed as follows:

Create the host's age key and add the host to `nix-secrets` before the first
switch, otherwise the secrets are not decrypted
([SECRETS.md](docs/SECRETS.md#adding-a-new-host)).

```bash
# Prepare the deployment environment
nix-shell -p git just

# Deploy using `just` & Justfile
just switch <hostname>
```

Some settings cannot be set by nix-darwin because macOS only changes them after
asking for the password of the user, so they have to be set once by hand.

```bash
# Encrypt the disk with FileVault. This prints a recovery key: store it in the
# password manager, it is the only way in if the password is lost
sudo fdesetup enable

# Check it: "FileVault is On."
fdesetup status

# Require the password immediately after sleep or screen saver begins
sysadminctl -screenLock immediate -password -

# Check it: the output should end in "screenLock delay is immediate"
sysadminctl -screenLock status
```

## How to add a new host

1. Copy an existing host directory under `modules/hosts/` (`alpha` for NixOS,
   `beta` for macOS) and change `hostName`.
2. Adjust the module list in its `default.nix`, including the users under
   `modules/users/` needed by the host, and set `users.primaryUser`.
3. For NixOS hosts, `device` in `disko.nix` and `_hardware.nix` are filled in
   during the installation.
4. Add its secrets file ([SECRETS.md](docs/SECRETS.md#adding-a-new-host)).

## References

Other nix configuration that inspired this one:

- [Misterio77/nix-config](https://github.com/Misterio77/nix-config)
- [ryan4yin/nix-config](https://github.com/ryan4yin/nix-config)
- [hlissner/dotfiles](https://github.com/hlissner/dotfiles)
- [drupol/infra](https://github.com/drupol/infra)
- [BirdeeHub/birdeeSystems](https://github.com/BirdeeHub/birdeeSystems)
- [Goxore/nixconf](https://github.com/Goxore/nixconf)

Also, for more information on the dendritic pattern see:

- [Dendritic Design](https://github.com/Doc-Steve/dendritic-design-with-flake-parts)
- [Dendrix](https://dendrix.oeiuwq.com/index.html)

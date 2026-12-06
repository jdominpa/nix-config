# Operations

Tasks the configuration cannot do by itself, and commands to check that the
running system matches it.

## Re-enrolling the TPM

Both disks unlock in the initrd with a TPM2 keyslot and a PIN, bound to PCR 7.
PCR 7 measures the Secure Boot state and keys, so it changes with a dbx update
from `fwupd`, new `sbctl` keys or toggling Secure Boot. The boot then asks for
the passphrase, and the TPM2 keyslot must be enrolled again on every LUKS
volume:

```sh
sudo systemd-cryptenroll --wipe-slot=tpm2 --tpm2-device=auto \
  --tpm2-with-pin=yes --tpm2-pcrs=7 /dev/disk/by-partlabel/<label>
```

After a wrong PIN the data disk can stay locked, since it is `nofail`. Unlock it
with `systemd-cryptsetup attach`.

## Checking the live system

```sh
# Secure Boot, lockdown, boot parameters
bootctl status | grep 'Secure Boot'
sudo sbctl status && sudo sbctl verify
cat /sys/kernel/security/lockdown
cat /proc/cmdline
ls /sys/class/iommu  # empty means the IOMMU is off

# Sysctls (the first group needs sudo for two keys)
sudo sysctl kernel.kptr_restrict kernel.yama.ptrace_scope \
  net.core.bpf_jit_harden vm.mmap_rnd_bits

# Firewall and listening sockets
sudo nft list ruleset | grep -E 'dport|policy'
ss -tulpn

# Disk keyslots (expected: one password and one tpm2 slot per disk)
sudo systemd-cryptenroll /dev/disk/by-partlabel/disk-system-luks
sudo systemd-cryptenroll /dev/disk/by-partlabel/disk-data-luks

# Mounts
for m in /boot /home /tmp /.snapshots /data/games /data/backup; do
  findmnt -n -o TARGET,OPTIONS "$m"
done

# Backup
systemctl status restic-backups-storagebox.timer
journalctl -u restic-backups-storagebox.service -n 50
restic-storagebox snapshots
```

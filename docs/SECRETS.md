# Secrets

All secrets are encrypted with [sops](https://github.com/getsops/sops) and age,
managed with [sops-nix](https://github.com/Mic92/sops-nix), and stored in a
separate **private repository**, `nix-secrets`, that this flake reads as its
`secrets` input (`flake = false`).

The files stay encrypted when fetched and in the `/nix/store`. sops-nix decrypts
them at every activation into `/run/secrets`, which is in RAM (a tmpfs on NixOS,
a RAM disk on macOS), so the plain values are never on disk. sops-nix also
copies the host's key there, as `/run/secrets.d/age-keys.txt`, readable by root
only.

The module [secrets.nix](../modules/system/core/secrets.nix) configures
`sops-nix`, and the modules that use a secret declare it next to the code that
reads it.

## Keys

Each host has its own age key pair that decrypts the secrets in the host's file.
The host key also decrypts any secrets shared with other hosts in shared files
under `common/`, but never secrets of other hosts.

The admin key serves as a recovery key and is never stored in any host. It can
decrypt and edit **every** and should only be loaded for a single command
without writing it to a file.

## Files and recipients

| File                  | Recipients                         |
| --------------------- | ---------------------------------- |
| `<host>.yaml`         | admin, `<host>`                    |
| `common/<topic>.yaml` | admin, only the hosts that read it |

A secret goes in the host's file by default. A value that several hosts must
share goes in a shared file named after its topic. A module reads a shared
secret by naming the file:

```nix
sops.secrets."<name>" = config.secretPresets.rootOnly // {
  sopsFile = "${inputs.secrets}/common/<topic>.yaml";
};
```

To change recipients, edit `.sops.yaml` and then, with a key that can decrypt
the file, run `sops updatekeys <file>` and `sops rotate -i <file>`. The rotation
is needed when a recipient is removed: `updatekeys` keeps the data key, which
the git history still holds wrapped to the removed key. Also change the values
the removed key could read.

## Decrypted file permissions

sops-nix writes each value to `/run/secrets/<name>`. Every secret uses one of
two presets from `config.secretPresets`, defined in
[secrets.nix](../modules/system/core/secrets.nix):

| Preset         | Mode / owner    | Use for                                           |
| -------------- | --------------- | ------------------------------------------------- |
| `rootOnly`     | `0400` `root`   | root-only consumers (system services, activation) |
| `userReadable` | `0400` `<user>` | services that run as the user, and the user       |

A module applies a preset to its secret instead of setting `owner` and `mode`
itself:

```nix
sops.secrets."<name>" = config.secretPresets.userReadable;
```

The group keeps the sops-nix default (the owner's primary group on NixOS,
`staff` on macOS), and with mode `0400` it gets no access. A `userReadable`
secret is readable by any process of the user.

## Adding or updating secrets

The `sops` command is needed to edit or add new secrets/files. To use sops
temporarily run:

```sh
nix shell nixpkgs#sops
```

On a host that already has its own key, the files it is a recipient of can be
edited with:

```sh
sudo env PATH="$PATH" SOPS_AGE_KEY_FILE=/var/lib/sops-nix/key.txt sops <file>
```

The admin key can be used in any host to edit any file with the command:

```sh
read -rs key; SOPS_AGE_KEY="$key" sops <file>; unset key
```

After commiting and pushing, run `just update secrets` in this repository and
declare the secret in the module that needs it. `flake.lock` pins `secrets`, so
a new or changed value is invisible here until the lock moves.

## Adding a new host

Installing the system itself is documented in the
[README.md](../README.md#deployment). A NixOS host gets its key from the admin
machine during the installation, so it skips step 1 and the switch in step 3.

1. **Create the host key** on the host:

   ```sh
   sudo install -d -m 700 /var/lib/sops-nix
   sudo env PATH="$PATH" age-keygen -o /var/lib/sops-nix/key.txt
   sudo env PATH="$PATH" age-keygen -y /var/lib/sops-nix/key.txt   # public key
   ```

   No recovery copy is needed: a lost host key is replaced, and the admin key
   re-encrypts the file to the new one.

2. **Add the host's file** in `nix-secrets`: add the public key under `keys` in
   `.sops.yaml` and a creation rule `^<host>\.yaml$` with `*admin` and the host,
   then create `<host>.yaml` with `sops` (see
   [Adding or updating secrets](#adding-or-updating-secrets)). Lastly, commit
   and push the changes.

3. **Update the input and switch** in this repository:

   ```sh
   just update secrets
   just switch <host>
   ```

Until the key is in place the host builds and boots without secrets. There is no
`/run/secrets` and the switch exits non-zero without writing a new secrets
generation.

## A host is lost or compromised

Its key exposes its own file and the shared files it is a recipient of, nothing
else:

1. Remove the host from `.sops.yaml`, its key, its rule and its entry in every
   shared rule. For each shared file it was on,
   [change the recipients](#files-and-recipients) and the values.
2. Delete the host's file. This stops nothing on its own: the old ciphertext is
   in the git history, and the old key can decrypt it.
3. Rotate every secret the host could read, starting with its own (for the
   backup credentials, see [BACKUPS.md](BACKUPS.md)).

To reinstall the same host, create a new host key and give it the old file with
the admin key: replace the host's public key in `.sops.yaml`, then
`sops updatekeys` and `sops rotate -i`.

**If the admin key leaks**, every file is exposed. Create a new admin key,
replace it in `.sops.yaml`, `updatekeys` and `rotate -i` every file, and rotate
every secret. Each host can do this for its own file with its host key.

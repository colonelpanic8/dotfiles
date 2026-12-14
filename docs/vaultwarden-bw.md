# Mirror Vaultwarden into pass

The personal Vaultwarden vault on jimi-hendnix is the source of truth for
credentials. `~/.password-store` is a read-only mirror of it, kept so scripts
and agents can keep using `pass show`. Make changes in the vault, not in pass:
the next sync overwrites pass edits to mirrored entries.

`vaultwarden-pass-sync` previews changes; `vaultwarden-pass-sync --apply`
writes them. It logs in with the master password in
`jimi-hendnix.taileb3aad.ts.net/vaultwarden`, reads every personal item, and
never writes to the vault. Organization items are not mirrored.

## Which entry an item becomes

- Items created by the former pass-to-vault sync carry a `pass-sync-path`
  custom field naming their entry.
- Other items get a new entry and a `bitwarden-id: <item id>` line linking it,
  so later renames in the vault keep the same entry. The new path is
  `<host>/<username>` from the first URI (`unknown-login` without a username)
  or `bitwarden/<item name>` without a URI. An existing entry is never taken
  over; the path gets the item id's first eight characters instead.
- Add a `bitwarden-id` line by hand to link an existing pass entry to a vault
  item.

Two items claiming one entry, or one item claiming two, stop the run before any
write.

## What an entry contains

The first line is a login's password, a card's number, an identity's SSN,
passport, or license number (chosen by path in `IDENTITY_FIELDS`), or a secure
note's hidden `value` field. The rest is `key: value` metadata: the username,
each URI as `url`, TOTP, card expiration and security code, every custom field,
and the vault's own notes as `notes`. Multiline values are written as YAML
literal blocks. Identities without a path mapping are skipped.

An entry the vault item already matches is left byte for byte. Otherwise the
entry is rebuilt on its previous layout: freeform lines and key order are kept,
changed values are replaced in place, and new keys are appended. For items
created from pass, a key whose custom field was deleted in the vault is
dropped. For other items, keys that exist only in pass are kept. Passkeys and
attachments are not mirrored.

An entry is removed when every item linked to it is in the trash, or its
`bitwarden-id` names an item that no longer exists. A run that would remove more
than `--max-removals` (default 10) entries stops instead. Entries with no vault
item are listed as pass-only and left alone. The master password entry is never
rewritten; a run reports it as skipped when it differs from the vault.

Every write goes through `pass insert` or `pass rm`, so each change is a commit
in the password store, and `git-sync-rs` pushes it to the other machines. The
helper reads back every written entry before reporting success. Decrypted data
and the master password stay in process memory, and the CLI profile lives in a
temporary directory in the user runtime directory.

## Writing to the vault

`vaultwarden-bw` runs the Bitwarden CLI against the vault with a fresh
session, on any machine with the password store:

```sh
vaultwarden-bw list items --search instagram
vaultwarden-bw get item <id> | jq '.login.username = "new"' | base64 -w0 | vaultwarden-bw edit item <id>
vaultwarden-bw get template item | jq '.name = "Example" | .login = {username: "me", password: "pw", uris: [{uri: "https://example.com"}]} | .notes = null' | base64 -w0 | vaultwarden-bw create item
```

Clear the template's placeholder `notes` when creating items.

## Operation

Vaultwarden 1.37.3 lacks a key-ID endpoint used by CLI 2026.9.0, so both
commands use CLI 2026.7.0 from a hash-pinned nixpkgs revision in
`nixos/packages/bitwarden-cli-vaultwarden/default.nix`.

The NixOS module `nixos/vaultwarden-jimi.nix` is imported only by jimi-hendnix
and asserts that hostname. It installs the sync and runs it every 15 minutes,
decrypting with the existing agenix GPG passphrase file. Manual runs use the
GPG agent, or the file named by `PASS_SYNC_GPG_PASSPHRASE_FILE` when set. A lock
prevents overlapping runs; `--only ENTRY` limits a run to one entry.

```sh
systemctl --user start vaultwarden-pass-sync.service
systemctl --user status vaultwarden-pass-sync.timer
journalctl --user -u vaultwarden-pass-sync.service -n 30
```

To build the sync command on its own:

```sh
cd /srv/dotfiles/nixos
nix build --impure --no-write-lock-file --no-link \
  .#nixosConfigurations.jimi-hendnix.config.system.build.vaultwarden-pass-sync
```

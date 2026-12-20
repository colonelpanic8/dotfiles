# Writing to Vaultwarden from the shell

The personal Vaultwarden vault on jimi-hendnix and `~/.password-store` are
maintained separately; nothing syncs them. Save a new or changed credential in
both.

`vaultwarden-bw` runs the Bitwarden CLI against the vault at
https://vault.colonelpanic8.duckdns.org with a fresh session, on any machine
with the password store. It logs in with the master password in
`jimi-hendnix.taileb3aad.ts.net/vaultwarden`, keeps the CLI profile in a
temporary directory under the user runtime directory, and logs out when the
command exits. The admin panel (`/admin`) is reachable only over the tailnet,
at https://jimi-hendnix.taileb3aad.ts.net:8222/admin.

```sh
vaultwarden-bw list items --search instagram
vaultwarden-bw get item <id> | jq '.login.username = "new"' | base64 -w0 | vaultwarden-bw edit item <id>
vaultwarden-bw get template item | jq '.name = "Example" | .login = {username: "me", password: "pw", uris: [{uri: "https://example.com"}]} | .notes = null' | base64 -w0 | vaultwarden-bw create item
```

Clear the template's placeholder `notes` when creating items.

Some items still carry a `pass-sync-path` custom field, and some pass entries a
`bitwarden-id: <item id>` line, from an earlier automatic sync (removed after
commit `691a852a`). They name each item's counterpart and are handy for
finding it.

Vaultwarden 1.37.3 lacks a key-ID endpoint used by CLI 2026.9.0, so the wrapper
uses CLI 2026.7.0 from a hash-pinned nixpkgs revision in
`nixos/packages/bitwarden-cli-vaultwarden/default.nix`.

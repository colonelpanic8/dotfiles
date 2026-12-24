set shell := ["bash", "-lc"]

# Repo-level helpers.
#
# NixOS workflows live under `nixos/justfile`, but it's useful to have a
# top-level command for populating the Cachix cache from a local machine.

cachix_cache := "colonelpanic8-dotfiles"
nixos_dir := "nixos"
railbird_stub := "nixos/ci/railbird-stub"
railbird_secrets_stub := "nixos/ci/railbird-secrets-stub"

# Build the NixOS system closure for `host` and push any new /nix/store paths to Cachix.
#
# Prereqs:
# - Cachix auth configured (either `cachix authtoken ...` or `CACHIX_AUTH_TOKEN` in env)
#
# Usage:
# - `just cachix-populate` (defaults to host=strixi-minaj)
# - `just cachix-populate host=railbird-sf`
cachix-populate host="strixi-minaj":
  #!/usr/bin/env bash
  set -euo pipefail
  command -v cachix >/dev/null
  command -v nix >/dev/null

  mapfile -t outs < <(
    nix build \
      --no-link \
      --no-write-lock-file \
      --print-build-logs \
      --print-out-paths \
      ./{{nixos_dir}}#nixosConfigurations.{{host}}.config.system.build.toplevel \
      --override-input railbird path:./{{railbird_stub}} \
      --override-input railbird-secrets ./{{railbird_secrets_stub}}
  )

  if [[ ${#outs[@]} -eq 0 ]]; then
    echo "nix build produced no output paths; refusing to run cachix push" >&2
    exit 1
  fi

  cachix push {{cachix_cache}} "${outs[@]}"

# Configure Cachix auth token from the clipboard (Wayland or X11), without echoing it.
#
# Usage:
# - Copy the token from Cachix UI
# - Run `just cachix-auth-from-clipboard`
cachix-auth-from-clipboard:
  #!/usr/bin/env bash
  set -euo pipefail
  command -v cachix >/dev/null

  if command -v wl-paste >/dev/null; then wl-paste --no-newline | cachix authtoken --stdin; printf '' | wl-copy; \
  elif command -v xclip >/dev/null; then xclip -o -selection clipboard | tr -d '\n' | cachix authtoken --stdin; printf '' | xclip -selection clipboard; \
  else echo "No clipboard tool found (expected wl-paste or xclip)." >&2; exit 1; fi

# Install or re-permission the repo as a shared machine-local checkout.
#
# Usage:
# - `just setup-shared-dotfiles`
# - `just setup-shared-dotfiles --target /srv/dotfiles --group wheel`
# - `just setup-shared-dotfiles --force-etc-nixos`
setup-shared-dotfiles *args:
  ./dotfiles/lib/bin/setup-shared-dotfiles {{args}}

# Refresh Antigravity pins from the stable release manifests for both platforms.
bump-antigravity:
  python3 nix-shared/antigravity/update.py

# Pull upstream agent skills into their vendor/ subtrees (needs a clean worktree).
update-vendored-skills:
  git subtree pull --squash --prefix vendor/janestreet-agent-skills https://github.com/janestreet/agent_skills master -m "vendor: update janestreet/agent_skills"

---
name: phone-adb
description: Connect to Ivan's Pixel 11 Pro Fold (Android phone) over wireless ADB via Tailscale using `~/.lib/bin/phone-adb`. Use whenever you need ADB access to Ivan's Fold — installing APKs, inspecting logcat, pulling screenshots, running intents, or debugging Android apps on the physical phone.
---

# Connecting to Ivan's Fold over Wireless ADB

Ivan's Android phone is `pixel-11-pro-fold` on Tailscale. Use `~/.lib/bin/phone-adb` (on `PATH` as `phone-adb`) rather than manually guessing IPs or ports.

## Commands

```bash
phone-adb                     # connect over Tailscale (prefers :5555, else mDNS port -> pins tcpip 5555)
phone-adb connect <port>      # connect to tailscale_ip:<port> when off-LAN and re-pin tcpip 5555
phone-adb pair [host:port]    # one-time wireless ADB pairing (auto-discovers via mDNS if omitted)
phone-adb status              # show `adb devices -l` and `adb mdns services`
```

Overrides via environment variables:
- `PHONE_ADB_HOST` — Tailscale hostname or IP (default: `pixel-11-pro-fold`).
- `PHONE_ADB_SERIAL` — hardware serial to prioritize in mDNS when multiple phones advertise on the same LAN (defaults to `67091FDDJ0007B` for `pixel-11-pro-fold`).
- `PHONE_ADB_PORT` — fixed `adbd` TCP port to pin (default: `5555`).

## How it works

1. Android's **Wireless debugging** assigns a fresh random port whenever it is toggled and only advertises that port via LAN mDNS (`_adb-tls-connect._tcp`).
2. `phone-adb` first tries `adb connect <tailscale-ip>:5555`.
3. If port `5555` isn't open (e.g. after the phone rebooted), it checks mDNS for the current random port, connects to that port over the **Tailscale IP** (bypassing Wi-Fi client isolation), and runs `adb tcpip 5555` so future connections work over Tailscale from anywhere — including cellular — until the phone next reboots.
4. When the phone is **off-LAN** (e.g. on cellular or another Wi-Fi) and port `5555` is closed after a reboot, mDNS cannot reach this host. Ask Ivan for the current random port shown on the phone under **Developer options → Wireless debugging** (under *IP address & Port*), then run:

```bash
phone-adb connect <port>
```

Because this machine is already paired (`~/.android/adbkey`), `phone-adb connect <port>` connects directly over Tailscale and pins `5555` again.

## Gotchas

- **Wireless debugging requires Wi-Fi to toggle on.** Once `adb tcpip 5555` is pinned, ADB over Tailscale keeps working even on cellular until the phone reboots.
- **mDNS support in `adb`:** nixpkgs' `android-tools` `adb` may be built without mDNS; `phone-adb` falls back to `avahi-browse`, or you can put Android SDK `platform-tools` first on `PATH` (e.g. inside a project's Android Nix shell).
- **Multiple attached devices:** If an emulator or Wear OS watch is also connected, pass `-s "$(tailscale ip -4 pixel-11-pro-fold):5555"` to subsequent `adb` commands.
- **Verify target:** Confirm the connected device before installing or poking UI:
  ```bash
  adb -s "$(tailscale ip -4 pixel-11-pro-fold):5555" shell getprop ro.product.model
  ```

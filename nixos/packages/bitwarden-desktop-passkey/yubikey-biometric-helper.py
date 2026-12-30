"""Unconditional USB YubiKey Slot 2 challenge-response unlock helper for Bitwarden Desktop.

Subcommands:
  key-present         Exit 0 if a YubiKey USB device is attached, 1 otherwise.
  has <user_id>       Exit 0 if a sealed key exists for user_id, 1 otherwise.
  enroll <user_id>    Read base64 UserKey from stdin, seal with Slot 2 chalresp, store on disk.
  unlock <user_id>    Unseal UserKey for user_id via Slot 2 chalresp and write base64 to stdout.
  authenticate        Verify a connected YubiKey answers a Slot 2 challenge-response.
  delete <user_id>    Remove any sealed key stored for user_id.
"""

import argparse
import base64
import ctypes
import json
import os
import re
import resource
import secrets
import subprocess
import sys
import tempfile
from pathlib import Path

from cryptography.hazmat.primitives import hashes
from cryptography.hazmat.primitives.ciphers.aead import AESGCM
from cryptography.hazmat.primitives.kdf.hkdf import HKDF

YUBICO_VENDOR_ID = "1050"
DEFAULT_SLOT = 2
HKDF_INFO = b"bitwarden-yubikey-slot2-v1"
AUTH_PROBE_CHALLENGE = "42697477617264656e597562694b6579"
SAFE_USER_ID = re.compile(r"^[A-Za-z0-9._-]+$")


def state_dir() -> Path:
    base = os.environ.get("XDG_DATA_HOME") or os.path.join(Path.home(), ".local", "share")
    return Path(base) / "bitwarden-yubikey"


def key_path(user_id: str) -> Path:
    if not SAFE_USER_ID.match(user_id):
        raise ValueError(f"Invalid user id: {user_id!r}")
    return state_dir() / f"{user_id}.json"


def yubikey_present() -> bool:
    usb_root = Path("/sys/bus/usb/devices")
    if not usb_root.is_dir():
        return True
    for vendor_file in usb_root.glob("*/idVendor"):
        try:
            if vendor_file.read_text(encoding="ascii").strip().lower() == YUBICO_VENDOR_ID:
                return True
        except OSError:
            continue
    return False


def chalresp(ykchalresp: str, slot: int, challenge_hex: str) -> bytes:
    proc = subprocess.run(
        [ykchalresp, f"-{slot}", "-x", challenge_hex],
        capture_output=True,
        text=True,
        timeout=5,
        check=False,
    )
    if proc.returncode != 0:
        err = proc.stderr.strip() or f"ykchalresp exited with status {proc.returncode}"
        raise RuntimeError(err)
    response_hex = proc.stdout.strip()
    if len(response_hex) != 40:
        raise RuntimeError("Unexpected challenge-response length from YubiKey")
    return bytes.fromhex(response_hex)


def derive_aes_key(response: bytes, challenge: bytes) -> bytes:
    return HKDF(
        algorithm=hashes.SHA256(),
        length=32,
        salt=challenge,
        info=HKDF_INFO,
    ).derive(response)


def cmd_enroll(ykchalresp: str, slot: int, user_id: str) -> None:
    if not yubikey_present():
        raise RuntimeError("No YubiKey connected")
    raw_b64 = sys.stdin.read(65536).strip()
    if not raw_b64:
        raise ValueError("Empty user key on stdin")
    # Validate base64 before sealing.
    base64.b64decode(raw_b64, validate=True)

    challenge = secrets.token_bytes(32)
    challenge_hex = challenge.hex()
    response = chalresp(ykchalresp, slot, challenge_hex)
    aes_key = derive_aes_key(response, challenge)

    nonce = secrets.token_bytes(12)
    ciphertext = AESGCM(aes_key).encrypt(nonce, raw_b64.encode("ascii"), user_id.encode("utf-8"))

    target = key_path(user_id)
    target.parent.mkdir(parents=True, exist_ok=True)
    os.chmod(target.parent, 0o700)

    payload = {
        "version": 1,
        "slot": slot,
        "challenge": challenge_hex,
        "nonce": nonce.hex(),
        "ciphertext": base64.b64encode(ciphertext).decode("ascii"),
    }

    fd, tmp_name = tempfile.mkstemp(prefix=f".{user_id}.", dir=target.parent)
    try:
        os.chmod(fd, 0o600)
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            json.dump(payload, fh)
            fh.write("\n")
        os.replace(tmp_name, target)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def cmd_unlock(ykchalresp: str, user_id: str) -> None:
    target = key_path(user_id)
    if not target.is_file():
        raise FileNotFoundError("No sealed YubiKey unlock record for user")
    if not yubikey_present():
        raise RuntimeError("No YubiKey connected")

    payload = json.loads(target.read_text(encoding="utf-8"))
    slot = int(payload.get("slot", DEFAULT_SLOT))
    challenge_hex = payload["challenge"]
    challenge = bytes.fromhex(challenge_hex)
    nonce = bytes.fromhex(payload["nonce"])
    ciphertext = base64.b64decode(payload["ciphertext"])

    response = chalresp(ykchalresp, slot, challenge_hex)
    aes_key = derive_aes_key(response, challenge)
    plaintext = AESGCM(aes_key).decrypt(nonce, ciphertext, user_id.encode("utf-8"))
    sys.stdout.write(plaintext.decode("ascii"))
    sys.stdout.write("\n")


def cmd_authenticate(ykchalresp: str, slot: int) -> None:
    if not yubikey_present():
        raise RuntimeError("No YubiKey connected")
    chalresp(ykchalresp, slot, AUTH_PROBE_CHALLENGE)


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--ykchalresp", default="ykchalresp")
    parser.add_argument("--slot", type=int, default=DEFAULT_SLOT)
    sub = parser.add_subparsers(dest="command", required=True)
    sub.add_parser("key-present")
    sub.add_parser("authenticate")
    for name in ("has", "enroll", "unlock", "delete"):
        p = sub.add_parser(name)
        p.add_argument("user_id")
    args = parser.parse_args()

    resource.setrlimit(resource.RLIMIT_CORE, (0, 0))
    if sys.platform.startswith("linux"):
        ctypes.CDLL(None).prctl(4, 0, 0, 0, 0)

    if args.command == "key-present":
        return 0 if yubikey_present() else 1
    if args.command == "has":
        return 0 if key_path(args.user_id).is_file() else 1
    if args.command == "delete":
        try:
            key_path(args.user_id).unlink()
        except FileNotFoundError:
            pass
        return 0
    if args.command == "authenticate":
        cmd_authenticate(args.ykchalresp, args.slot)
        return 0
    if args.command == "enroll":
        cmd_enroll(args.ykchalresp, args.slot, args.user_id)
        return 0
    if args.command == "unlock":
        cmd_unlock(args.ykchalresp, args.user_id)
        return 0
    return 2


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except Exception as error:
        print(f"{type(error).__name__}: {error}", file=sys.stderr)
        raise SystemExit(1) from None

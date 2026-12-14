#!/usr/bin/env python3
"""Mirror the personal Vaultwarden vault into pass. The vault is never written."""

import argparse
import copy
import fcntl
import json
import os
import re
import shlex
import signal
import subprocess
import sys
import tempfile
import textwrap
import uuid
from pathlib import Path
from urllib.parse import urlparse

SERVER = "https://jimi-hendnix.taileb3aad.ts.net:8222"
MASTER_ENTRY = "jimi-hendnix.taileb3aad.ts.net/vaultwarden"
# Custom field naming the pass entry of an item created from pass.
MARKER = "pass-sync-path"
# Pass metadata key naming the vault item of an entry created from the vault.
ID_KEY = "bitwarden-id"
NOTES_START = "\n\n--- pass metadata ---\n"
# AES-CBC padding and base64 framing keep 7400 UTF-8 bytes below 10000 encrypted characters.
NOTES_BYTES = 7400
BW_COMMAND = "bw"
MAX_REMOVALS = 10

LOGIN, SECURE_NOTE, CARD, IDENTITY = 1, 2, 3, 4
TYPE_KEYS = {
    LOGIN: "login",
    SECURE_NOTE: "secureNote",
    CARD: "card",
    IDENTITY: "identity",
}
# New items under these pass prefixes are created with this type instead of a login.
NEW_ITEM_TYPES = {"cards/": CARD}
# The first line of these pass entries is this field of the identity item.
IDENTITY_FIELDS = {
    "social-security-number": "ssn",
    "documents/passport": "passportNumber",
    "documents/drivers-license": "licenseNumber",
}
LOGIN_KEYS = {
    "user",
    "username",
    "login",
    "email",
    "url",
    "uri",
    "website",
    "totp",
    "otpauth",
}
USER_KEYS = ("user", "username", "login")
URL_KEYS = ("url", "uri", "website")
TOTP_KEYS = ("totp", "otpauth")
EXPIRATION_KEYS = ("expiration", "expiration date")
CARD_KEYS = {"card number", "security-code", *EXPIRATION_KEYS}
LINKED_FIELD = 3
KEY_LINE = re.compile(r"^([\w -]+):\s*(.*)$")
CARD_BRANDS = (
    ("Visa", ((4, 4),)),
    ("Amex", ((34, 34), (37, 37))),
    ("Mastercard", ((51, 55), (2221, 2720))),
    ("Discover", ((6011, 6011), (644, 649), (65, 65), (622126, 622925))),
)


def run(command, *, env=None, stdin=None):
    result = subprocess.run(
        command,
        input=stdin,
        env=env,
        capture_output=True,
        text=True,
        timeout=180,
        check=False,
    )
    if result.returncode:
        raise RuntimeError(f"{Path(command[0]).name} failed (secret output suppressed)")
    return result.stdout


def pass_env(root):
    env = dict(os.environ, PASSWORD_STORE_DIR=str(root))
    env["PASSWORD_STORE_GPG_OPTS"] = "--batch --no-tty"
    passphrase_file = os.getenv("PASS_SYNC_GPG_PASSPHRASE_FILE")
    if passphrase_file:
        passphrase_file = os.path.expandvars(passphrase_file)
        if any(c.isspace() for c in passphrase_file):
            raise RuntimeError("GPG passphrase file path must not contain whitespace")
        env["PASSWORD_STORE_GPG_OPTS"] += (
            " --pinentry-mode loopback --passphrase-file " + passphrase_file
        )
    return env


def read_pass(name, root):
    return run(["pass", "show", name], env=pass_env(root))


def write_pass(name, contents, root):
    run(
        ["pass", "insert", "--multiline", "--force", name],
        env=pass_env(root),
        stdin=contents,
    )


def remove_pass(name, root):
    run(["pass", "rm", "--force", name], env=pass_env(root))


def source_entry(path, contents):
    lines = contents.splitlines()
    if not lines:
        raise RuntimeError(f"Empty password-store entry: {path}")
    metadata_text = "\n".join(lines[1:]).strip()
    metadata_lines = metadata_text.splitlines()
    metadata = {}
    spans = []
    index = 0
    while index < len(metadata_lines):
        start = index
        match = KEY_LINE.match(metadata_lines[index])
        index += 1
        if match:
            key, value = match[1].lower(), match[2]
            if value in {"|", "|-", "|+"}:
                block = []
                while index < len(metadata_lines) and (
                    not metadata_lines[index] or metadata_lines[index][0].isspace()
                ):
                    block.append(metadata_lines[index])
                    index += 1
                value = textwrap.dedent("\n".join(block)) + (
                    "" if value == "|-" else "\n"
                )
            metadata[key] = value
            spans.append((start, index, key, value))
    return {
        "path": path,
        "password": lines[0],
        "username": next(
            (metadata[k] for k in (*USER_KEYS, "email") if k in metadata),
            path_username(path),
        ),
        "uris": [metadata[k] for k in URL_KEYS if metadata.get(k)],
        "fields": metadata,
        "field_spans": spans,
        "totp": next(
            (line for line in lines[1:] if line.startswith("otpauth://")),
            metadata.get("totp") or metadata.get("otpauth"),
        ),
        "metadata": metadata_text,
    }


def path_username(path):
    """The username implied by a `domain/username` path, if any."""
    parent = Path(path).parent
    leaf = Path(path).name
    if (
        str(parent) != "."
        and "." in parent.name
        and leaf not in {"unknown-login", "token", "api-key", "password"}
    ):
        return leaf
    return None


def markers(item):
    return [f.get("value") for f in item.get("fields") or [] if f.get("name") == MARKER]


def card_brand(number):
    for brand, ranges in CARD_BRANDS:
        for low, high in ranges:
            prefix = number[: len(str(low))]
            if (
                len(prefix) == len(str(low))
                and prefix.isdigit()
                and low <= int(prefix) <= high
            ):
                return brand
    return "Other"


def parse_expiration(value):
    """Return (month, four-digit year) from MM/YY or MM/YYYY, else None."""
    match = re.fullmatch(r"\s*(\d{1,2})\s*/\s*(\d{2}|\d{4})\s*", value or "")
    if not match or not 1 <= int(match[1]) <= 12:
        return None
    year = match[2] if len(match[2]) == 4 else "20" + match[2]
    return str(int(match[1])), year


# The functions below map a pass entry onto a vault item, the way the former
# pass-to-vault sync wrote them. An item equal to that mapping of its entry is
# already mirrored, so its entry is left exactly as written.


def set_or_pop(mapping, key, value):
    if value:
        mapping[key] = value
    else:
        mapping.pop(key, None)


def update_login(item, source):
    login = item.setdefault("login", {})
    set_or_pop(login, "password", source["password"])
    if source["username"] is not None:
        set_or_pop(login, "username", source["username"])
    uris = login.get("uris") or []
    for uri in source["uris"]:
        if not any(u["uri"] == uri for u in uris):
            uris.append({"uri": uri, "match": None})
    if uris:
        login["uris"] = uris
    if source["totp"]:
        login["totp"] = source["totp"]
    return LOGIN_KEYS, set(), {}


def update_card(item, source):
    card = item.setdefault("card", {})
    fields = source["fields"]
    number = re.sub(r"\s", "", source["password"])
    set_or_pop(card, "number", number)
    card["brand"] = card_brand(number)
    consumed = {"card number"}
    for key in EXPIRATION_KEYS:
        expiration = parse_expiration(fields.get(key))
        if expiration:
            card["expMonth"], card["expYear"] = expiration
            consumed.add(key)
            break
    if "security-code" in fields:
        set_or_pop(card, "code", fields["security-code"])
        consumed.add("security-code")
    return consumed, consumed, {}


def update_identity(item, source):
    identity = item.setdefault("identity", {})
    set_or_pop(identity, IDENTITY_FIELDS[source["path"]], source["password"])
    return set(), set(), {}


def update_secure_note(item, source):
    item.setdefault("secureNote", {"type": 0})
    return {"value"}, {"value"}, {"value": source["password"]}


UPDATERS = {
    LOGIN: update_login,
    SECURE_NOTE: update_secure_note,
    CARD: update_card,
    IDENTITY: update_identity,
}


def desired_item(source, existing=None):
    if existing:
        item = copy.deepcopy(existing)
    else:
        item_type = next(
            (
                t
                for prefix, t in NEW_ITEM_TYPES.items()
                if source["path"].startswith(prefix)
            ),
            LOGIN,
        )
        item = {
            "type": item_type,
            "name": source["path"],
            TYPE_KEYS[item_type]: {},
            "fields": [],
            "notes": None,
            "favorite": False,
            "reprompt": 0,
        }
    skipped_fields, skipped_notes, hidden_fields = UPDATERS[item["type"]](item, source)
    fields = [f for f in item.get("fields") or [] if f.get("name") != MARKER]
    values = {k: v for k, v in source["fields"].items() if k not in skipped_fields}
    for name, value in {**values, **hidden_fields}.items():
        existing_field = next(
            (f for f in fields if (f.get("name") or "").lower() == name), None
        )
        if existing_field is None:
            fields.append({"name": name, "value": value, "type": 1})
        else:
            existing_field["value"] = value
    fields.append({"name": MARKER, "value": source["path"], "type": 0})
    item["fields"] = fields
    notes = (item.get("notes") or "").split(NOTES_START, 1)[0]
    metadata_lines = source["metadata"].splitlines()
    for start, end, key, _ in source["field_spans"]:
        if key in skipped_notes:
            metadata_lines[start:end] = [None] * (end - start)
    structured = [
        (sum(len(line) for line in metadata_lines[start:end]), start, end)
        for start, end, key, value in source["field_spans"]
        if key not in skipped_notes and source["fields"].get(key) == value
    ]
    for _, start, end in sorted(structured, reverse=True):
        if (
            len(
                (
                    notes
                    + NOTES_START
                    + "\n".join(line for line in metadata_lines if line is not None)
                ).encode("utf-8")
            )
            <= NOTES_BYTES
        ):
            break
        metadata_lines[start:end] = [None] * (end - start)
    metadata = "\n".join(line for line in metadata_lines if line is not None).strip()
    if (
        len((notes + (NOTES_START + metadata if metadata else "")).encode("utf-8"))
        > NOTES_BYTES
    ):
        raise RuntimeError(
            f"Notes for {source['path']} exceed the CLI's encrypted-size budget"
        )
    if metadata:
        item["notes"] = notes + NOTES_START + metadata
    elif NOTES_START in (item.get("notes") or ""):
        item["notes"] = notes or None
    return item


def mirrored(path, item, contents):
    try:
        return desired_item(source_entry(path, contents), item) == item
    except RuntimeError:
        return False


class Metadata:
    """Pass metadata as ordered `key: value` fields and freeform lines."""

    def __init__(self, text):
        parsed = source_entry("", "\n" + text)
        lines = parsed["metadata"].splitlines()
        self.segments = []
        position = 0
        for start, end, key, value in parsed["field_spans"]:
            self.segments += [[None, line, [line]] for line in lines[position:start]]
            self.segments.append([key, value, lines[start:end]])
            position = end
        self.segments += [[None, line, [line]] for line in lines[position:]]

    def __contains__(self, key):
        return any(s[0] == key for s in self.segments)

    def keys(self):
        return {s[0] for s in self.segments if s[0]}

    def get(self, key):
        return next((s[1] for s in self.segments if s[0] == key), None)

    def find(self, keys):
        return [s for s in self.segments if s[0] in keys]

    def add(self, key, value):
        self.segments.append([key.lower(), value, field_lines(key, value)])

    def set(self, key, value):
        matches = self.find({key.lower()})
        if not matches:
            self.add(key, value)
            return
        first = matches[0]
        first[1:] = [value, field_lines(first[2][0].split(":", 1)[0].strip(), value)]
        self.drop(matches[1:])

    def remove(self, key):
        self.drop(self.find({key}))

    def drop(self, segments):
        self.segments = [s for s in self.segments if not any(s is d for d in segments)]

    def text(self):
        return "\n".join(line for s in self.segments for line in s[2]).strip()


def field_key(name):
    return re.sub(r"[^\w -]+", "-", name).strip(" -") or "field"


def field_lines(key, value):
    if "\n" not in value:
        return [f"{key}: {value}"]
    body = value.removesuffix("\n")
    header = f"{key}: |" if value.endswith("\n") else f"{key}: |-"
    return [header] + [f"  {line}" if line else "" for line in body.split("\n")]


def apply_login(meta, path, login):
    username = login.get("username") or ""
    user_keys = [k for k in USER_KEYS if k in meta]
    if not username:
        for key in user_keys:
            meta.remove(key)
    elif user_keys:
        meta.set(user_keys[0], username)
    elif meta.get("email") != username and (
        "email" in meta or path_username(path) != username
    ):
        meta.set("user", username)

    uris = [u["uri"] for u in login.get("uris") or [] if u.get("uri")]
    meta.drop([s for s in meta.find(URL_KEYS) if s[1] not in uris])
    present = {s[1] for s in meta.find(URL_KEYS)}
    for uri in uris:
        if uri not in present:
            meta.add("url", uri)
            present.add(uri)

    totp = login.get("totp") or ""
    otp_lines = [
        s for s in meta.segments if s[0] is None and s[1].startswith("otpauth://")
    ]
    totp_keys = [k for k in TOTP_KEYS if k in meta]
    if not totp:
        meta.drop(otp_lines)
        for key in totp_keys:
            meta.remove(key)
    elif otp_lines:
        otp_lines[0][1:] = [totp, [totp]]
        meta.drop(otp_lines[1:])
    elif totp_keys:
        meta.set(totp_keys[0], totp)
    else:
        meta.add("totp", totp)


def apply_card(meta, card):
    month, year = card.get("expMonth"), str(card.get("expYear") or "")
    expiration_keys = [k for k in EXPIRATION_KEYS if k in meta]
    if month and year:
        year = year if len(year) == 4 else "20" + year
        if not (
            expiration_keys
            and parse_expiration(meta.get(expiration_keys[0]))
            == (str(int(month)), year)
        ):
            key = expiration_keys[0] if expiration_keys else "expiration"
            meta.set(key, f"{int(month):02d}/{year}")
    else:
        for key in expiration_keys:
            meta.remove(key)
    if card.get("code"):
        meta.set("security-code", card["code"])
    else:
        meta.remove("security-code")
    if card.get("cardholderName"):
        meta.set("cardholder", card["cardholderName"])


def first_line(path, item):
    kind = item["type"]
    if kind == LOGIN:
        return (item.get("login") or {}).get("password") or ""
    if kind == CARD:
        return (item.get("card") or {}).get("number") or ""
    if kind == IDENTITY:
        return (item.get("identity") or {}).get(IDENTITY_FIELDS[path]) or ""
    return next(
        (
            f.get("value") or ""
            for f in item.get("fields") or []
            if f.get("name") == "value"
        ),
        "",
    )


def render_entry(path, item, existing=None):
    """The pass entry for an item, keeping the layout of what it replaces."""
    vault_notes, managed, block = (item.get("notes") or "").partition(NOTES_START)
    if managed:
        base = block
    elif existing is not None:
        base = "\n".join(existing.splitlines()[1:])
    else:
        base = ""
    meta = Metadata(base)
    structural = LOGIN_KEYS | {ID_KEY}
    if item["type"] == LOGIN:
        apply_login(meta, path, item.get("login") or {})
    elif item["type"] == CARD:
        apply_card(meta, item.get("card") or {})
        structural |= CARD_KEYS
    fields = [
        f
        for f in item.get("fields") or []
        if f.get("name")
        and f["name"] != MARKER
        and f.get("type") != LINKED_FIELD
        and not (item["type"] == SECURE_NOTE and f["name"] == "value")
    ]
    names = set()
    for field in fields:
        key = field_key(field["name"])
        names.add(key.lower())
        meta.set(key, field.get("value") or "")
    if managed:
        # Every metadata key of a pass-created item became a custom field, so
        # a key without one was deleted in the vault.
        for key in meta.keys() - names - structural:
            meta.remove(key)
    notes_key = "vault-notes" if "notes" in names else "notes"
    if vault_notes.strip():
        meta.set(notes_key, vault_notes.strip())
    else:
        meta.remove(notes_key)
    if not markers(item):
        meta.set(ID_KEY, item["id"])
    text = meta.text()
    return first_line(path, item) + "\n" + (text + "\n" if text else "")


def new_path(item, taken):
    login = item.get("login") or {}
    host = None
    for entry in login.get("uris") or []:
        uri = entry.get("uri") or ""
        hostname = urlparse(uri if "://" in uri else "https://" + uri).hostname
        if hostname and "." in hostname:
            host = hostname.removeprefix("www.")
            break
    clean = lambda text: re.sub(r"[/\x00-\x1f]+", "-", text).strip(" .-")
    if host:
        path = f"{host}/{clean(login.get('username') or '') or 'unknown-login'}"
    else:
        path = f"bitwarden/{clean(item.get('name') or '') or item['id']}"
    if path in taken:
        path += "-" + item["id"][:8]
    return path


def unsupported(item, path):
    if item["type"] not in TYPE_KEYS:
        return f"unsupported item type {item['type']}"
    if item["type"] == IDENTITY and path not in IDENTITY_FIELDS:
        return "identity without an IDENTITY_FIELDS mapping"
    return None


def plan(items, entries, only=None):
    """Return (writes, removals, skipped, pass_only) for mirroring items into entries.

    `entries` maps every pass path to its decrypted contents.
    """
    linked = {}
    for path, contents in entries.items():
        item_id = source_entry(path, contents)["fields"].get(ID_KEY)
        if item_id:
            linked.setdefault(item_id, []).append(path)
    mirrored_items = [
        i for i in items if not i.get("deletedDate") and not i.get("organizationId")
    ]
    targets = {}
    problems = []
    unlinked = []
    for item in mirrored_items:
        paths = list(dict.fromkeys(markers(item) + linked.get(item["id"], [])))
        if not paths:
            unlinked.append(item)
        elif len(paths) > 1:
            problems.append(f"Vault item {item['id']} links to {', '.join(paths)}")
        elif paths[0] in targets:
            problems.append(f"{paths[0]} is linked from two vault items")
        else:
            targets[paths[0]] = item
    for item in unlinked:
        targets[new_path(item, set(entries) | set(targets))] = item
    if problems:
        raise RuntimeError("No changes made:\n" + "\n".join(problems))

    selected = lambda path: not only or path in only
    writes, skipped = [], []
    for path, item in sorted(targets.items()):
        if not selected(path):
            continue
        reason = unsupported(item, path)
        if reason:
            skipped.append((path, reason))
            continue
        existing = entries.get(path)
        if existing is not None and mirrored(path, item, existing):
            continue
        contents = render_entry(path, item, existing)
        if existing is not None and existing.rstrip("\n") == contents.rstrip("\n"):
            continue
        if path == MASTER_ENTRY:
            skipped.append(
                (path, "differs from the vault; update the master entry by hand")
            )
        else:
            writes.append((path, existing is None, contents))

    known = {i["id"]: i for i in items}
    removals, pass_only = [], []
    for path in sorted(entries):
        if path in targets or not selected(path):
            continue
        linking = [i for i in items if path in markers(i)]
        item_id = source_entry(path, entries[path])["fields"].get(ID_KEY)
        if item_id:
            linking.append(known.get(item_id, {"deletedDate": "permanently deleted"}))
        if linking and all(i.get("deletedDate") for i in linking):
            removals.append(path)
        elif not linking and not path.endswith("-tmp"):
            pass_only.append(path)
    return writes, removals, skipped, pass_only


class Vault:
    def __init__(self, command, directory):
        self.command = command
        self.env = dict(os.environ, BITWARDENCLI_APPDATA_DIR=directory)
        for name in ("BW_SESSION", "BW_CLIENTID", "BW_CLIENTSECRET"):
            self.env.pop(name, None)

    def call(self, *args):
        return run([*self.command, *args], env=self.env)

    def login(self, server, email, password):
        identifier = uuid.uuid5(
            uuid.NAMESPACE_URL, f"vaultwarden-pass-sync:{server}:{email}:{Path.home()}"
        )
        Path(self.env["BITWARDENCLI_APPDATA_DIR"], "data.json").write_text(
            json.dumps({"global_applicationId_appId": str(identifier)})
        )
        self.call("config", "server", server)
        self.env["PASS_SYNC_MASTER_PASSWORD"] = password
        try:
            self.env["BW_SESSION"] = self.call(
                "login",
                email,
                "--passwordenv",
                "PASS_SYNC_MASTER_PASSWORD",
                "--raw",
                "--nointeraction",
            ).strip()
        finally:
            self.env.pop("PASS_SYNC_MASTER_PASSWORD", None)

    def items(self):
        """Live, archived, and trashed items; `list items` alone omits the latter two."""
        self.call("sync")
        items = {}
        for flags in ((), ("--archived",), ("--trash",)):
            for item in json.loads(self.call("list", "items", *flags)):
                items[item["id"]] = item
        return list(items.values())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--apply", action="store_true", help="write changes (default: preview)"
    )
    parser.add_argument("--server", default=SERVER)
    parser.add_argument("--email", default="ivanmalison@gmail.com")
    parser.add_argument("--master-entry", default=MASTER_ENTRY)
    parser.add_argument(
        "--store",
        type=Path,
        default=Path(os.getenv("PASSWORD_STORE_DIR", Path.home() / ".password-store")),
    )
    parser.add_argument("--bw-command", default=BW_COMMAND)
    parser.add_argument(
        "--only", action="append", help="sync only this pass entry (repeatable)"
    )
    parser.add_argument(
        "--max-removals",
        type=int,
        default=MAX_REMOVALS,
        help="refuse to run when more entries than this would be removed",
    )
    args = parser.parse_args()
    os.umask(0o077)
    runtime = Path(os.getenv("XDG_RUNTIME_DIR", f"/run/user/{os.getuid()}"))
    with (runtime / "vaultwarden-pass-sync.lock").open("w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            print("Another vaultwarden-pass-sync is running; skipping this invocation.")
            return
        paths = sorted(
            p.relative_to(args.store).as_posix()[:-4]
            for p in args.store.rglob("*.gpg")
            if not p.is_symlink() and ".git" not in p.relative_to(args.store).parts
        )
        entries = {p: read_pass(p, args.store) for p in paths}
        if args.master_entry not in entries:
            raise RuntimeError(f"Missing master password entry {args.master_entry}")
        password = entries[args.master_entry].splitlines()[0]
        with tempfile.TemporaryDirectory(
            prefix="vaultwarden-pass-", dir=runtime
        ) as directory:
            vault = Vault(shlex.split(args.bw_command), directory)
            vault.login(args.server, args.email, password)
            try:
                items = vault.items()
            finally:
                vault.call("logout")
        only = set(args.only or [])
        writes, removals, skipped, pass_only = plan(items, entries, only)
        created = sum(new for _, new, _ in writes)
        print(
            f"Vault items: {len(items)}; pass entries: {len(entries)}; create: {created}; update: {len(writes) - created}; remove: {len(removals)}; skip: {len(skipped)}; pass-only: {len(pass_only)}",
            flush=True,
        )
        for path, reason in skipped:
            print(f"skip: {path} ({reason})")
        for path in pass_only:
            print(f"pass-only (not in the vault): {path}")
        if len(removals) > args.max_removals:
            raise RuntimeError(
                f"{len(removals)} removals exceed --max-removals {args.max_removals}: "
                + ", ".join(removals)
            )
        if not args.apply:
            for path, new, _ in writes:
                print(f"{'create' if new else 'update'}: {path}")
            for path in removals:
                print(f"remove: {path}")
            print("Preview only. Run with --apply to sync.")
            return
        for path, _, contents in writes:
            write_pass(path, contents, args.store)
        for path in removals:
            remove_pass(path, args.store)
        for path, _, contents in writes:
            if read_pass(path, args.store).rstrip("\n") != contents.rstrip("\n"):
                raise RuntimeError(f"Verification failed for {path}")
        for path in removals:
            if (args.store / f"{path}.gpg").exists():
                raise RuntimeError(f"Verification failed for removal of {path}")
        print(
            f"Wrote {len(writes)} and removed {len(removals)} entries; all verified.",
            flush=True,
        )


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda signum, _frame: sys.exit(128 + signum))
    try:
        main()
    except (RuntimeError, subprocess.TimeoutExpired, OSError) as error:
        print(f"vaultwarden-pass-sync: {error}", file=sys.stderr)
        sys.exit(1)

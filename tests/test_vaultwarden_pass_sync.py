import copy
import runpy
import unittest
from pathlib import Path

SYNC = runpy.run_path(
    str(
        Path(__file__).resolve().parents[1]
        / "dotfiles/lib/bin/vaultwarden-pass-sync.py"
    )
)
plan = SYNC["plan"]


def pass_created(path, contents, identifier="one"):
    """A vault item as the former pass-to-vault sync wrote it."""
    item = SYNC["desired_item"](SYNC["source_entry"](path, contents))
    item["id"] = identifier
    return item


def vault_login(identifier="native", **login):
    return {
        "id": identifier,
        "name": "Example",
        "type": 1,
        "login": login,
        "fields": [],
        "notes": None,
    }


def field(item, name, value=None):
    found = [f for f in item["fields"] if f["name"] == name]
    if value is None:
        item["fields"].remove(found[0])
    elif found:
        found[0]["value"] = value
    else:
        item["fields"].append({"name": name, "value": value, "type": 1})


def apply(entries, writes, removals):
    entries = dict(entries)
    for path, _, contents in writes:
        entries[path] = contents
    for path in removals:
        del entries[path]
    return entries


class SyncTest(unittest.TestCase):
    def assertConverged(self, items, entries):
        writes, removals, _, _ = plan(items, entries)
        self.assertEqual((writes, removals), ([], []))

    def test_mirrored_entries_are_left_as_written(self):
        contents = "secret\nuser: alice\nfreeform line\nhint: blue\notpauth://totp/x?secret=A\n"
        entries = {"example.com/alice": contents}
        self.assertConverged([pass_created("example.com/alice", contents)], entries)

    def test_vault_edits_replace_values_and_keep_layout(self):
        path = "example.com/alice"
        contents = "secret\nuser: alice\nfreeform line\nhint: blue\nold: gone\n"
        item = pass_created(path, contents)
        item["login"]["password"] = "rotated"
        item["login"]["username"] = "alice2"
        field(item, "hint", "green")
        field(item, "old")
        field(item, "added", "new")
        writes, _, _, _ = plan([item], {path: contents})
        self.assertEqual(
            writes,
            [
                (
                    path,
                    False,
                    "rotated\nuser: alice2\nfreeform line\nhint: green\nadded: new\n",
                )
            ],
        )
        self.assertConverged([item], apply({path: contents}, writes, []))

    def test_new_vault_item_gets_a_linked_entry_without_clobbering(self):
        existing = {"example.com/bob": "other\n"}
        item = vault_login(
            "abcdef12-0000",
            username="bob",
            password="pw",
            uris=[{"uri": "https://www.example.com/login"}],
        )
        item["notes"] = "line one\nline two"
        writes, _, _, _ = plan([item], existing)
        self.assertEqual(
            writes,
            [
                (
                    "example.com/bob-abcdef12",
                    True,
                    "pw\nuser: bob\nurl: https://www.example.com/login\nnotes: |-\n  line one\n  line two\nbitwarden-id: abcdef12-0000\n",
                )
            ],
        )
        entries = apply(existing, writes, [])
        self.assertConverged([item], entries)
        item["login"]["username"] = "bobby"
        writes, _, _, _ = plan([item], entries)
        self.assertEqual([w[0] for w in writes], ["example.com/bob-abcdef12"])
        self.assertIn("user: bobby\n", writes[0][2])

    def test_linked_entry_keeps_pass_only_keys(self):
        path = "example.com/carol"
        contents = "pw\nrecovery: kept\nbitwarden-id: native\n"
        item = vault_login(
            username="carol", password="new", uris=[{"uri": "https://example.com"}]
        )
        writes, _, _, _ = plan([item], {path: contents})
        self.assertEqual(
            writes[0][2],
            "new\nrecovery: kept\nbitwarden-id: native\nurl: https://example.com\n",
        )

    def test_removals_follow_the_trash_only_when_no_live_copy_remains(self):
        trashed = pass_created("example.com/gone", "pw\n", "a")
        trashed["deletedDate"] = "2026-01-01"
        old_copy = pass_created("cards/visa", "4111\n", "b")
        old_copy["deletedDate"] = "2026-01-01"
        live_copy = pass_created("cards/visa", "4111\n", "c")
        entries = {
            "example.com/gone": "pw\n",
            "cards/visa": "4111\n",
            "example.com/deleted": "pw\nbitwarden-id: missing\n",
            "example.com/pass-only": "pw\n",
        }
        _, removals, _, pass_only = plan([trashed, old_copy, live_copy], entries)
        self.assertEqual(removals, ["example.com/deleted", "example.com/gone"])
        self.assertEqual(pass_only, ["example.com/pass-only"])

    def test_master_password_entry_is_never_rewritten(self):
        path = SYNC["MASTER_ENTRY"]
        item = pass_created(path, "old\n")
        item["login"]["password"] = "new"
        writes, _, skipped, _ = plan([item], {path: "old\n"})
        self.assertEqual(writes, [])
        self.assertEqual([s[0] for s in skipped], [path])

    def test_multiline_fields_round_trip_as_yaml_literals(self):
        item = vault_login("key", password="pw")
        field(item, "keystore", "line1\nline2\n")
        writes, _, _, _ = plan([item], {})
        source = SYNC["source_entry"](writes[0][0], writes[0][2])
        self.assertEqual(source["fields"]["keystore"], "line1\nline2\n")

    def test_conflicting_links_stop_before_any_write(self):
        one = pass_created("example.com/alice", "pw\n", "a")
        two = copy.deepcopy(one)
        two["id"] = "b"
        with self.assertRaisesRegex(RuntimeError, "linked from two vault items"):
            plan([one, two], {"example.com/alice": "pw\n"})

    def test_card_values_come_from_the_vault(self):
        path = "cards/visa"
        contents = "4111 1111\nexpiration: 01/27\nsecurity-code: 123\n"
        item = pass_created(path, contents)
        item["card"].update(expMonth="3", expYear="2029", code="999")
        writes, _, _, _ = plan([item], {path: contents})
        self.assertEqual(
            writes[0][2], "41111111\nexpiration: 03/2029\nsecurity-code: 999\n"
        )


if __name__ == "__main__":
    unittest.main()

import json
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def prompt(text="Use the browser"):
    return {"type": "user", "message": {"content": text}}


def tool(name, result, *, tab_id=None, error=False, call_id="call", args=None):
    return [
        {
            "type": "assistant",
            "message": {
                "content": [
                    {
                        "type": "tool_use",
                        "id": call_id,
                        "name": "mcp__claude-in-chrome__" + name,
                        "input": args or ({} if tab_id is None else {"tabId": tab_id}),
                    }
                ]
            },
        },
        {
            "type": "user",
            "message": {
                "content": [
                    {
                        "type": "tool_result",
                        "tool_use_id": call_id,
                        "content": [
                            {"type": "text", "text": text}
                            for text in (
                                result if isinstance(result, list) else [result]
                            )
                        ],
                        "is_error": error,
                    }
                ]
            },
        },
    ]


def context(*tab_ids):
    return tool(
        "tabs_context_mcp",
        json.dumps(
            {
                "availableTabs": [{"tabId": tab_id} for tab_id in tab_ids],
                "tabGroupId": 77,
            }
        ),
    )


def close(tab_id, *, error=False):
    return tool(
        "tabs_close_mcp",
        "Close failed"
        if error
        else f"Closed tab {tab_id}. Group is now empty (auto-removed).",
        tab_id=tab_id,
        error=error,
    )


class BrowserCleanupTest(unittest.TestCase):
    def run_hook(self, entries, **payload):
        with tempfile.TemporaryDirectory() as directory:
            transcript = Path(directory) / "session.jsonl"
            transcript.write_text("\n".join(json.dumps(entry) for entry in entries))
            result = subprocess.run(
                [str(ROOT / "dotfiles/lib/bin/agent-browser-cleanup")],
                input=json.dumps({"transcript_path": str(transcript), **payload}),
                text=True,
                capture_output=True,
                check=True,
            )
        self.assertEqual(result.stderr, "")
        return json.loads(result.stdout) if result.stdout else None

    def test_unclosed_group_blocks_completion(self):
        result = self.run_hook([prompt(), *context(11)])
        self.assertEqual(result["decision"], "block")
        self.assertIn("createIfEmpty: false", result["reason"])

    def test_closed_group_allows_completion(self):
        self.assertIsNone(self.run_hook([prompt(), *context(11), *close(11)]))

    def test_closing_one_tab_leaves_other_tabs_pending(self):
        self.assertIsNotNone(self.run_hook([prompt(), *context(11, 12), *close(11)]))

    def test_failed_close_still_blocks(self):
        self.assertIsNotNone(
            self.run_hook([prompt(), *context(11), *close(11, error=True)])
        )

    def test_blank_created_tab_blocks(self):
        self.assertIsNotNone(
            self.run_hook(
                [
                    prompt(),
                    *tool("tabs_create_mcp", "Created new tab. Tab ID: 11"),
                ]
            )
        )

    def test_batch_tab_context_blocks(self):
        self.assertIsNotNone(
            self.run_hook(
                [
                    prompt(),
                    *tool(
                        "browser_batch",
                        '\n\nTab Context:\n- Available tabs:\n  • tabId 11: "New Tab" ("")',
                    ),
                ]
            )
        )

    def test_empty_context_allows_completion(self):
        self.assertIsNone(self.run_hook([prompt(), *context()]))

    def test_read_only_context_without_a_group_does_not_trigger_cleanup(self):
        for text in (
            "This session has no tab group of its own. Any tabs opened earlier...",
            "No MCP tab groups found. Use createIfEmpty: true to create one.",
        ):
            with self.subTest(text=text):
                self.assertIsNone(
                    self.run_hook([prompt(), *tool("tabs_context_mcp", text)])
                )

    def test_detached_tab_is_not_silently_forgotten(self):
        self.assertIsNotNone(
            self.run_hook(
                [
                    prompt(),
                    *tool("tabs_create_mcp", "Created new tab. Tab ID: 11"),
                    *tool(
                        "tabs_context_mcp", "This session has no tab group of its own."
                    ),
                ]
            )
        )

    def test_user_shared_tabs_are_excluded_even_in_trailing_tab_context(self):
        shared = {
            "availableTabs": [
                {"tabId": 11, "shared": True},
                {"tabId": 12},
                {"tabId": 13},
            ],
            "sharedTabId": 12,
        }
        opened = tool(
            "tabs_context_mcp",
            [
                json.dumps(shared),
                "\n\nTab Context:\n- Available tabs:\n  • tabId 11: title\n  • tabId 12: title\n  • tabId 13: title",
            ],
        )
        self.assertIsNotNone(self.run_hook([prompt(), *opened]))
        self.assertIsNone(self.run_hook([prompt(), *opened, *close(13)]))

    def test_batch_close_requires_matching_request_and_confirmation(self):
        actions = [{"name": "tabs_close_mcp", "input": {"tabId": 11}}]
        confirmed = "[tabs_close_mcp] Closed tab 11. Group is now empty (auto-removed)."
        for value in (actions, json.dumps(actions)):
            with self.subTest(actions=value):
                batch = tool("browser_batch", confirmed, args={"actions": value})
                self.assertIsNone(self.run_hook([prompt(), *context(11), *batch]))
        for result, requested in (
            (confirmed, []),
            (confirmed.replace("11.", "12."), actions),
            ("[get_page_text] " + confirmed, actions),
            ("[tabs_close_mcp] Could not close tab.", actions),
        ):
            with self.subTest(result=result):
                batch = tool("browser_batch", result, args={"actions": requested})
                self.assertIsNotNone(self.run_hook([prompt(), *context(11), *batch]))

    def test_page_content_cannot_clear_pending_tab(self):
        page = tool("get_page_text", '{"availableTabs": [], "sharedTabId": 11}')
        self.assertIsNotNone(self.run_hook([prompt(), *context(11), *page]))

    def test_batch_close_does_not_discard_other_tabs(self):
        batch = tool(
            "browser_batch",
            [
                "[tabs_close_mcp] Closed tab 11. 1 tab(s) remain.",
                "\n\nTab Context:\n- Available tabs:\n  • tabId 12: title",
            ],
            args={"actions": [{"name": "tabs_close_mcp", "input": {"tabId": 11}}]},
        )
        self.assertIsNotNone(self.run_hook([prompt(), *context(11, 12), *batch]))
        self.assertIsNone(
            self.run_hook([prompt(), *context(11, 12), *batch, *close(12)])
        )

    def test_browser_inventory_does_not_require_cleanup(self):
        self.assertIsNone(
            self.run_hook(
                [
                    prompt(),
                    *tool("list_connected_browsers", '[{"name": "Browser 1"}]'),
                ]
            )
        )

    def test_failed_browser_connection_does_not_require_cleanup(self):
        self.assertIsNone(
            self.run_hook(
                [
                    prompt(),
                    *tool("tabs_context_mcp", "Browser unavailable", error=True),
                ]
            )
        )

    def test_new_prompt_does_not_reopen_old_cleanup(self):
        self.assertIsNone(
            self.run_hook([prompt(), *context(11), prompt("Unrelated task")])
        )

    def test_hook_cannot_loop_when_browser_is_unavailable(self):
        self.assertIsNone(
            self.run_hook([prompt(), *context(11)], stop_hook_active=True)
        )

    def test_non_browser_turn_allows_completion(self):
        self.assertIsNone(self.run_hook([prompt("Edit a file")]))

    def test_missing_transcript_allows_completion(self):
        self.assertIsNone(
            self.run_hook([], transcript_path="/nonexistent/session.jsonl")
        )


if __name__ == "__main__":
    unittest.main()

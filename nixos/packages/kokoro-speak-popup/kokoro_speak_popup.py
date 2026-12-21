#!/usr/bin/env python3
"""Floating "reading aloud" indicator with a Stop button for kokoro_speak.

By default Stop signals this popup's own process group, which kokoro_speak
sets up to hold curl, ffplay and the popup. With --target-pid, Stop signals
only that process. Either way the popup exits once its parent (or the
target) is gone.
"""

import argparse
import os
import signal
import sys

import gi

gi.require_version("Gdk", "4.0")
gi.require_version("Gtk", "4.0")
gi.require_version("Pango", "1.0")
gi.require_version("Gtk4LayerShell", "1.0")
from gi.repository import Gdk, GLib, Gtk, Pango  # noqa: E402
from gi.repository import Gtk4LayerShell as LayerShell  # noqa: E402

CSS = b"""
window.kokoro-popup {
  background: transparent;
}
.kokoro-card {
  background-color: rgba(24, 24, 30, 0.94);
  color: #f2f2f5;
  border-radius: 14px;
  border: 1px solid rgba(255, 255, 255, 0.10);
  padding: 10px 10px 10px 14px;
}
.kokoro-dot {
  color: #6ee7a8;
  animation: kokoro-pulse 1.2s ease-in-out infinite alternate;
}
@keyframes kokoro-pulse {
  from { opacity: 1.0; }
  to { opacity: 0.25; }
}
.kokoro-title {
  font-weight: bold;
}
.kokoro-snippet {
  color: rgba(242, 242, 245, 0.65);
  font-size: smaller;
}
button.kokoro-stop {
  background-image: none;
  background-color: #e5484d;
  color: white;
  border: none;
  border-radius: 9px;
  padding: 4px 14px;
  font-weight: bold;
}
button.kokoro-stop:hover {
  background-color: #f2555a;
}
"""

ANCHORS = {
    "top": LayerShell.Edge.TOP,
    "bottom": LayerShell.Edge.BOTTOM,
    "left": LayerShell.Edge.LEFT,
    "right": LayerShell.Edge.RIGHT,
}


def pid_alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def build_window(app: Gtk.Application, args: argparse.Namespace) -> None:
    provider = Gtk.CssProvider()
    provider.load_from_data(CSS)
    Gtk.StyleContext.add_provider_for_display(Gdk.Display.get_default(), provider, Gtk.STYLE_PROVIDER_PRIORITY_APPLICATION)

    window = Gtk.ApplicationWindow(application=app, title="Kokoro")
    window.add_css_class("kokoro-popup")

    LayerShell.init_for_window(window)
    LayerShell.set_namespace(window, "kokoro-speak")
    LayerShell.set_layer(window, LayerShell.Layer.OVERLAY)
    LayerShell.set_keyboard_mode(window, LayerShell.KeyboardMode.NONE)
    for edge in args.anchor.split("-"):
        LayerShell.set_anchor(window, ANCHORS[edge], True)
        LayerShell.set_margin(window, ANCHORS[edge], args.margin)

    card = Gtk.Box(orientation=Gtk.Orientation.HORIZONTAL, spacing=12)
    card.add_css_class("kokoro-card")

    dot = Gtk.Label(label="●")
    dot.add_css_class("kokoro-dot")
    card.append(dot)

    text_box = Gtk.Box(orientation=Gtk.Orientation.VERTICAL, spacing=2)
    text_box.set_valign(Gtk.Align.CENTER)
    title = Gtk.Label(label="Reading aloud", xalign=0)
    title.add_css_class("kokoro-title")
    text_box.append(title)
    if args.text:
        snippet = Gtk.Label(label=" ".join(args.text.split()), xalign=0)
        snippet.add_css_class("kokoro-snippet")
        snippet.set_ellipsize(Pango.EllipsizeMode.END)
        snippet.set_max_width_chars(42)
        snippet.set_width_chars(min(42, len(args.text)))
        text_box.append(snippet)
    card.append(text_box)

    button = Gtk.Button(label="Stop")
    button.add_css_class("kokoro-stop")
    button.set_valign(Gtk.Align.CENTER)
    def stop(*_args) -> None:
        if args.target_pid:
            try:
                os.kill(args.target_pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            app.quit()
        else:
            os.killpg(os.getpgrp(), signal.SIGTERM)

    button.connect("clicked", stop)
    card.append(button)

    window.set_child(card)
    window.present()

    parent = os.getppid()

    def watch_parent() -> bool:
        if os.getppid() != parent or (args.target_pid and not pid_alive(args.target_pid)):
            app.quit()
            return False
        return True

    GLib.timeout_add(500, watch_parent)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--text", default="", help="Text being read, shown as a one-line preview.")
    parser.add_argument("--target-pid", type=int, default=0, help="Signal only this pid on Stop.")
    parser.add_argument(
        "--anchor",
        default=os.environ.get("KOKORO_POPUP_ANCHOR", "bottom-right"),
        help="Screen edge(s) to anchor to, e.g. top, bottom-right, top-left. Default: bottom-right",
    )
    parser.add_argument("--margin", type=int, default=int(os.environ.get("KOKORO_POPUP_MARGIN", "24")))
    args = parser.parse_args()

    if any(edge not in ANCHORS for edge in args.anchor.split("-")):
        parser.error(f"invalid --anchor {args.anchor!r}")
    if not LayerShell.is_supported():
        print("kokoro_speak_popup: compositor lacks wlr-layer-shell", file=sys.stderr)
        return 1

    app = Gtk.Application(application_id=None)
    try:
        gi.require_version("GLibUnix", "2.0")
        from gi.repository import GLibUnix

        signal_add = GLibUnix.signal_add
    except (ImportError, ValueError):
        signal_add = GLib.unix_signal_add
    signal_add(GLib.PRIORITY_DEFAULT, signal.SIGTERM, lambda: app.quit() or False)
    app.connect("activate", lambda a: build_window(a, args))
    return app.run([sys.argv[0]])


if __name__ == "__main__":
    raise SystemExit(main())

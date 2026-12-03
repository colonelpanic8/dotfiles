import base64
import json
import re
import subprocess
import tempfile
from pathlib import Path
from urllib.request import urlopen

PINS = Path(__file__).with_name("sources.json")
GOOGLE_DOWNLOADS = "https://storage.googleapis.com/antigravity-public"
CLI_DOWNLOADS = f"{GOOGLE_DOWNLOADS}/antigravity-cli"
HUB_DOWNLOADS = f"{GOOGLE_DOWNLOADS}/antigravity-hub"
HUB_MANIFEST = "https://antigravity-hub-auto-updater-974169037036.us-central1.run.app/manifest/latest-x64-linux.yml"
IDE_FEED = (
    "https://antigravity-ide-auto-updater-974169037036.us-central1.run.app/api/update"
)
ACP_REGISTRY = "https://raw.githubusercontent.com/agentclientprotocol/registry/main/antigravity-acp/agent.json"
LINUX_PLATFORMS = {"x86_64-linux": "linux-x64", "aarch64-linux": "linux-arm"}


def fetch(url):
    with urlopen(url, timeout=30) as response:
        return response.read().decode()


def sri(algorithm, hex_digest):
    digest = bytes.fromhex(hex_digest)
    if len(digest) != int(algorithm.removeprefix("sha")) // 8:
        raise ValueError(f"Invalid {algorithm} digest length")
    return f"{algorithm}-{base64.b64encode(digest).decode()}"


def cli_release():
    version = fetch(f"{CLI_DOWNLOADS}/latest").strip()
    manifest = json.loads(fetch(f"{CLI_DOWNLOADS}/{version}/manifest.json"))
    if manifest["version"] != version:
        raise ValueError("Antigravity CLI release and manifest versions differ")
    sources = {}
    for system, platform in {**LINUX_PLATFORMS, "aarch64-darwin": "darwin-arm"}.items():
        asset = manifest["platforms"][platform]
        sources[system] = {"url": asset["url"], "hash": sri("sha512", asset["sha512"])}
    return {"version": version, "sources": sources}


def acp_release():
    manifest = json.loads(fetch(ACP_REGISTRY))
    binary = manifest["distribution"]["binary"]
    sources = {}
    for system, platform in {
        "x86_64-linux": "linux-x86_64",
        "aarch64-linux": "linux-aarch64",
    }.items():
        asset = binary[platform]
        sources[system] = {
            "url": asset["archive"],
            "hash": sri("sha256", asset["sha256"]),
        }
    return {"version": manifest["version"], "sources": sources}


def hub_release(previous_sources):
    manifest = fetch(HUB_MANIFEST)
    match = re.search(
        rf"{re.escape(HUB_DOWNLOADS)}/([\d.]+)-(\d+)/linux-x64/Antigravity\.AppImage\b",
        manifest,
    )
    if match is None:
        raise ValueError("Antigravity Hub manifest is missing the Linux release URL")
    version, build_id = match.groups()
    sources = {}
    for system, platform in LINUX_PLATFORMS.items():
        url = f"{HUB_DOWNLOADS}/{version}-{build_id}/{platform}/Antigravity.tar.gz"
        previous = previous_sources.get(system, {})
        if previous.get("url") == url:
            sources[system] = previous
        else:
            result = subprocess.check_output(
                ["nix", "store", "prefetch-file", "--json", url]
            )
            sources[system] = {"url": url, "hash": json.loads(result)["hash"]}
    return {"version": version, "buildId": build_id, "sources": sources}


def ide_release():
    releases = set()
    sources = {}
    for system, platform in {
        "x86_64-linux": "linux-x64",
        "aarch64-linux": "linux-arm64",
    }.items():
        manifest = json.loads(fetch(f"{IDE_FEED}/{platform}/stable/latest"))
        url = manifest["url"].replace(" ", "%20")
        match = re.search(r"/antigravity/stable/([\d.]+)-(\d+)/", url)
        if match is None:
            raise ValueError(
                f"Antigravity IDE manifest has an unexpected URL for {platform}"
            )
        releases.add((match[1], match[2], manifest["productVersion"]))
        sources[system] = {"url": url, "hash": sri("sha256", manifest["sha256hash"])}
    if len(releases) != 1:
        raise ValueError("Antigravity IDE manifests point to different releases")
    version, _, vscode_version = releases.pop()
    return {"version": version, "vscodeVersion": vscode_version, "sources": sources}


def main():
    previous = json.loads(PINS.read_text()) if PINS.exists() else {}
    releases = {
        "antigravity-cli": cli_release(),
        "antigravity-acp": acp_release(),
        "antigravity-ide": ide_release(),
        "antigravity-hub": hub_release(
            previous.get("antigravity-hub", {}).get("sources", {})
        ),
    }
    if releases != previous:
        with tempfile.NamedTemporaryFile(
            mode="w", dir=PINS.parent, delete=False
        ) as output:
            pending = Path(output.name)
            try:
                json.dump(releases, output, indent=2, sort_keys=True)
                output.write("\n")
                output.flush()
                pending.chmod(PINS.stat().st_mode & 0o777 if PINS.exists() else 0o664)
                pending.replace(PINS)
            finally:
                pending.unlink(missing_ok=True)
    for package, release in releases.items():
        print(f"{package} {release['version']}")


if __name__ == "__main__":
    main()

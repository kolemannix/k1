#!/usr/bin/env python3
# Writes the license texts of every crate linked into the bundled binaries to $1
import json
import pathlib
import subprocess
import sys

host = ""
for line in subprocess.check_output(["rustc", "-vV"], text=True).splitlines():
    if line.startswith("host: "):
        host = line[len("host: "):]

meta = json.loads(subprocess.check_output(
    ["cargo", "metadata", "--format-version", "1", "--features", "lsp", "--filter-platform", host]))
packages = {p["id"]: p for p in meta["packages"]}
nodes = {n["id"]: n for n in meta["resolve"]["nodes"]}

# === crates reachable from k1 over normal (non-dev, non-build) dependencies ===
root = meta["resolve"]["root"]
linked = set()
stack = [root]
while stack:
    for dep in nodes[stack.pop()]["deps"]:
        if dep["pkg"] not in linked and any(k["kind"] is None for k in dep["dep_kinds"]):
            linked.add(dep["pkg"])
            stack.append(dep["pkg"])

# === each crate's own license files (a workspace member's sit one or two levels up),
# then those of C sources it bundles; a crate that ships none keeps its declared id ===
PATTERNS = ["LICEN[CS]E*", "COPYING*", "NOTICE*", "UNLICENSE*", "COPYRIGHT*"]
with open(sys.argv[1], "w") as out:
    for pkg in sorted((packages[i] for i in linked), key=lambda p: (p["name"], p["version"])):
        crate_dir = pathlib.Path(pkg["manifest_path"]).parent
        files = []
        for d in [crate_dir, crate_dir.parent, crate_dir.parent.parent]:
            for pattern in PATTERNS:
                files += sorted(f for f in d.glob(pattern) if f.is_file())
            if files:
                break
        files += sorted(crate_dir.glob("*/LICENSE"))
        out.write(f"{'=' * 78}\n{pkg['name']} {pkg['version']}: {pkg['license']}\n{pkg['repository'] or ''}\n{'=' * 78}\n\n")
        for f in files:
            out.write(f"--- {f.name} ---\n{f.read_text(errors='replace').strip()}\n\n")

#!/usr/bin/env python3
"""Install the locked proof environment in a separate opam root, then build."""
from pathlib import Path
import argparse
import os
import subprocess

HERE = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path("/tmp/wcetac-formal-opam"))
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--build-dir", type=Path, default=Path("/tmp/wcetac-formal-build"))
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("jobs must be positive")
    root = args.root.resolve()
    global_root = Path.home() / ".opam"
    if root == global_root or global_root in root.parents:
        parser.error("use an isolated root, not the user's global opam root")
    marker = root / ".wcetac-formal-root"
    if root.exists() and any(root.iterdir()) and not marker.is_file():
        parser.error("refusing to change an existing unmarked opam root")
    root.mkdir(parents=True, exist_ok=True)
    marker.write_text("Isolated wcetac proof dependencies\n")
    env = os.environ.copy()
    env["OPAMROOT"] = str(root)
    env.pop("OPAMSWITCH", None)

    def opam(*arguments):
        subprocess.run(["opam", "--cli=2.1", *arguments], env=env, check=True)

    if not (root / "config").exists():
        opam("init", "--bare", "--no-setup", "--disable-sandboxing", "--yes",
             "default", "https://opam.ocaml.org")
    opam("switch", "import", "--switch=wcetac", "--yes", f"--jobs={args.jobs}",
         str(HERE / "dependencies.lock"))
    opam("exec", "--switch=wcetac", "--", "python3", str(HERE / "build.py"),
         "--build-dir", str(args.build_dir.resolve()))


if __name__ == "__main__":
    main()

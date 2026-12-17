"""Run the Obsidian vault syncs in order: packages, publications, then People sections.

Run by `make`. A step that fails doesn't stop the others, but the
exit code is then 1. Dry run unless --apply.

  /usr/bin/python3 -I sync_all.py [--apply]
"""
import pathlib
import subprocess
import sys

HERE = pathlib.Path(__file__).resolve().parent
STEPS = ("sync_packages.py", "sync_publications.py", "people_sections.py")


def main(args):
    failed = [s for s in STEPS if subprocess.run([sys.executable, "-I", str(HERE / s), *args]).returncode]
    if failed:
        print(f"FAILED: {', '.join(failed)}", file=sys.stderr)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))

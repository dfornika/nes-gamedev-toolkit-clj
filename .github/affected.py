#!/usr/bin/env python3
"""Which tests does a change need? Used by workflows/ci.yml on pull requests.

    git diff --name-only BASE HEAD | .github/affected.py     what those files affect
    .github/affected.py --all                                everything

Prints lines for $GITHUB_OUTPUT:

    zeropage=true        run zeropage's tests
    cartridj=true        run cartridj's and asset-tools' JVM tests
    games=poco hopper    the games to test and build
    tests=poco hopper    whose tests to run in the games' Node build (`cartridj`
                         is the toolkit's own, which need the emulator)

A project is affected if one of its files changed, or if it uses (:local/root in
its deps.edn, in any alias) one that is. Files that belong to no project affect
everything, apart from those in IGNORED.
"""

import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent

# Nothing CI tests is made from these. (resources/assets is the drawings: games are
# built from the data their importers made of them, which is in the games.)
IGNORED = re.compile(r"^(docs/|resources/|LICENSE$|\.gitignore$|\.github/workflows/site\.yml$)|\.md$")

PROJECTS = {str(p.parent.relative_to(ROOT)) for d in ("libs", "games") for p in (ROOT / d).glob("*/deps.edn")}


def references(project, pattern):
    """The projects that a project's deps.edn mentions in this way."""
    text = re.sub(r";.*", "", (ROOT / project / "deps.edn").read_text())
    for path in re.findall(pattern, text):
        target = (ROOT / project / path).resolve()
        for other in PROJECTS:
            if other != project and target.is_relative_to(ROOT / other):
                yield other


USES = {p: set(references(p, r':local/root\s+"([^"]+)"')) for p in PROJECTS}


def with_users(projects):
    """These projects, those that use them, those that use those..."""
    found = set(projects)
    while True:
        more = {p for p in PROJECTS if USES[p] & found} - found
        if not more:
            return found
        found |= more


def project_of(file):
    return next((p for p in PROJECTS if file.startswith(p + "/")), None)


def affected(files):
    files = [f for f in files if f and not IGNORED.search(f)]
    if any(project_of(f) is None for f in files):
        return PROJECTS
    return with_users({project_of(f) for f in files})


def main():
    hit = PROJECTS if "--all" in sys.argv[1:] else affected(sys.stdin.read().splitlines())
    # (a game has a build.clj; platform-kit is only code that games share)
    games = sorted(Path(p).name for p in hit if p.startswith("games/") and (ROOT / p / "build.clj").exists())
    # cartridj's tests try it on a few real games: its JVM tests have their sources as
    # paths, and the Node ones (here and in games/live/test) require them
    jvm_tries = set(references("libs/cartridj", r'"(\.\./\.\./games/[^"]+)"'))
    sources = [f.read_text() for d in ("games/live/test", "libs/cartridj/test/cljs") for f in (ROOT / d).rglob("*.clj*")]
    node_tries = {p for p in PROJECTS if p.startswith("games/")
                  and any(f"[{Path(p).name}." in s for s in sources)}
    toolkit = bool(hit & ({"libs/cartridj"} | node_tries))
    print("zeropage=" + str("libs/zeropage" in hit).lower())
    print("cartridj=" + str(bool(hit & ({"libs/cartridj", "libs/asset-tools"} | jvm_tries))).lower())
    print("games=" + " ".join(games))
    print("tests=" + " ".join((["cartridj"] if toolkit else []) + games))


if __name__ == "__main__":
    main()

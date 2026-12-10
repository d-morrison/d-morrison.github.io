"""Count the links between Morrison-Lab notes sites.

Usage: python3 count_links.py DIR... > links.csv

Each DIR is a clone of one notes repository, named for its site
(for example ../mds for https://morrison-lab.github.io/mds/).
For each ordered pair of those sites, the script counts the URLs of the form
https://morrison-lab.github.io/<to>/ in the .qmd source of <from>,
skipping build output, vendored extensions, outtakes, git submodules and symlinks,
and writes the pairs with a nonzero count as CSV rows `from,to,links`.
The Teaching page reads the result from data/notes-sites/links.csv.
"""
import csv
import os
import re
import sys
from collections import Counter

SKIP = {"_site", "_freeze", "docs", ".git", ".quarto", "_extensions",
        "node_modules", "outtakes", ".terms-from", "renv"}
URL = re.compile(r"(?:morrison-lab|d-morrison)\.github\.io/([a-z0-9]+)/", re.I)


def submodule_dirs(root):
    """Absolute paths of the git submodules that root/.gitmodules lists."""
    path = os.path.join(root, ".gitmodules")
    if not os.path.exists(path):
        return set()
    with open(path, encoding="utf-8") as f:
        text = f.read()
    return {
        os.path.normpath(os.path.join(root, m.group(1)))
        for m in re.finditer(r"^\s*path\s*=\s*(\S+)", text, re.M)
    }


def qmd_files(root):
    submodules = submodule_dirs(root)
    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        dirnames[:] = [
            d for d in dirnames
            if d not in SKIP
            and not os.path.islink(os.path.join(dirpath, d))
            and os.path.normpath(os.path.join(dirpath, d)) not in submodules
        ]
        for name in filenames:
            path = os.path.join(dirpath, name)
            if name.endswith(".qmd") and not os.path.islink(path):
                yield path


def count_links(roots):
    sites = {os.path.basename(os.path.normpath(r)): r for r in roots}
    counts = Counter()
    for src, root in sites.items():
        for path in qmd_files(root):
            with open(path, encoding="utf-8", errors="ignore") as f:
                text = f.read()
            for match in URL.finditer(text):
                dst = match.group(1).lower()
                if dst != src and dst in sites:
                    counts[(src, dst)] += 1
    return counts


def main(argv):
    if not argv:
        sys.exit(__doc__)
    counts = count_links(argv)
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["from", "to", "links"])
    for (src, dst), n in sorted(counts.items(), key=lambda kv: (-kv[1], kv[0])):
        writer.writerow([src, dst, n])


if __name__ == "__main__":
    main(sys.argv[1:])

"""Count the links between Morrison-Lab notes sites.

Usage: python3 count_links.py DIR... > links.csv

Each DIR is a clone of one notes repository, named for its site
(for example ../mds for https://morrison-lab.github.io/mds/).
For each ordered pair of those sites, the script counts, in the tracked .qmd source of <from>,
the URLs of the form https://morrison-lab.github.io/<to>/
and the cross-site references of the form @<to>:id.
A URL of a page that is now a redirect stub (`redirect-stub: true`)
counts toward the site the stub redirects to,
so an old mds address of a page that moved to lads counts as a link to lads.
Redirect stubs themselves, outtakes and vendored extensions are skipped,
and git grep skips submodules and does not follow symlinks.
The script writes the pairs with a nonzero count as CSV rows `from,to,links`.
The Lecture notes page reads the result from data/notes-sites/links.csv.
"""
import csv
import os
import re
import subprocess
import sys
from collections import Counter

EXCLUDE = [":(exclude)**/outtakes/**", ":(exclude)_extensions/**"]
TARGET = re.compile(r'location\.replace\("https://morrison-lab\.github\.io/([a-z0-9]+)/')


def git(repo, *args):
    """Run git in repo and return its standard output."""
    result = subprocess.run(["git", "-C", repo, *args],
                            capture_output=True, text=True, check=False)
    return result.stdout


def redirect_stubs(repo):
    """Paths of repo's redirect stubs, and the site each one redirects to."""
    stubs = {}
    for path in git(repo, "grep", "-l", "redirect-stub: true", "--", "*.qmd").splitlines():
        with open(os.path.join(repo, path), encoding="utf-8") as f:
            match = TARGET.search(f.read())
        stubs[path] = match.group(1) if match else None
    return stubs


def main(dirs):
    sites = {os.path.basename(os.path.normpath(d)): d for d in dirs}
    names = "|".join(sorted(sites))
    pattern = (r"morrison-lab\.github\.io/(%s)/[A-Za-z0-9_./-]*|@(%s):"
               % (names, names))
    stubs = {site: redirect_stubs(repo) for site, repo in sites.items()}
    moved = {}
    for site, site_stubs in stubs.items():
        for path, target in site_stubs.items():
            if target:
                page = os.path.basename(path).replace(".qmd", ".html")
                moved[(site, page)] = target
    counts = Counter()
    for source, repo in sites.items():
        out = git(repo, "grep", "-noE", pattern, "--", "*.qmd", *EXCLUDE)
        for line in out.splitlines():
            path, _, hit = line.split(":", 2)
            if path in stubs[source]:
                continue
            url = re.match(r"morrison-lab\.github\.io/([a-z0-9]+)/([^#]*)", hit)
            if url:
                target = url.group(1)
                page = os.path.basename(url.group(2))
                target = moved.get((target, page), target)
            else:
                target = hit[1:-1]
            if target != source:
                counts[(source, target)] += 1
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["from", "to", "links"])
    for (source, target), n in sorted(counts.items()):
        writer.writerow([source, target, n])


if __name__ == "__main__":
    main(sys.argv[1:])

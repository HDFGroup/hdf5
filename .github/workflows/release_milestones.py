#!/usr/bin/env python3
"""
Create an "HDF5 X.Y.Z" milestone for every hdf5_X_Y_Z release branch that has
none, so the README progress badges can track the release. Versions already
released are skipped, and existing milestones (open or closed) are left alone.

Environment:
  GITHUB_TOKEN       token with issues: write
  GITHUB_REPOSITORY  owner/repo, default HDFGroup/hdf5
"""

import os
import re
import sys
import urllib.error

from update_progress import API, latest_release, request

BRANCH_RE = re.compile(r"^refs/heads/hdf5_(\d+)_(\d+)_(\d+)$")


def missing_milestones(refs, milestone_titles, latest):
    """Titles of milestones to create, lowest version first."""
    base = latest[0] if latest else (0, 0, 0)
    existing = set(milestone_titles)
    wanted = set()
    for ref in refs:
        m = BRANCH_RE.match(ref)
        if not m:
            continue
        version = tuple(int(x) for x in m.groups())
        if version > base:
            wanted.add(version)
    titles = ["HDF5 " + ".".join(str(x) for x in v) for v in sorted(wanted)]
    return [t for t in titles if t not in existing]


def all_milestone_titles(token, repo):
    titles, page = [], 1
    while True:
        batch = request(token, "GET", f"{API}/repos/{repo}/milestones?state=all&per_page=100&page={page}")
        titles += [m["title"] for m in batch]
        if len(batch) < 100:
            return titles
        page += 1


def main(argv):
    dry_run = "--dry-run" in argv
    token = os.getenv("GITHUB_TOKEN")
    repo = os.getenv("GITHUB_REPOSITORY", "HDFGroup/hdf5")

    try:
        refs = [r["ref"] for r in request(token, "GET", f"{API}/repos/{repo}/git/matching-refs/heads/hdf5_")]
        latest = latest_release(request(token, "GET", f"{API}/repos/{repo}/releases?per_page=100"))
        todo = missing_milestones(refs, all_milestone_titles(token, repo), latest)
    except (urllib.error.URLError, ValueError) as e:
        print(f"::error::Could not read branches, releases or milestones: {e}", file=sys.stderr)
        return 1

    if not todo:
        print("Every release branch has a milestone.")
    for title in todo:
        if dry_run:
            print(f"Would create milestone: {title}")
            continue
        try:
            request(token, "POST", f"{API}/repos/{repo}/milestones", {"title": title})
            print(f"::notice::Created milestone {title}")
        except urllib.error.URLError as e:
            print(f"::error::Could not create milestone {title}: {e}", file=sys.stderr)
            return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))

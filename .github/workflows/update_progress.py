#!/usr/bin/env python3
"""
Release-progress badges for the README.

Tracks one release per slot (major, minor, patch), each tied to an open
"HDF5 X.Y.Z" milestone, counts its project items by Priority and Status, and
writes shields.io endpoint JSON for every badge to a gist in one request.

Environment:
  GITHUB_TOKEN           token with gist, read:project and repo read access
  GIST_ID                gist holding the badge files (omit with --dry-run)
  GITHUB_REPOSITORY      owner/repo, default HDFGroup/hdf5
  GITHUB_PROJECT_NUMBER  org project to count items in, default 39
  RELEASE_MILESTONE_{MAJOR,MINOR,PATCH}
                         optional exact milestone title to force for a slot
"""

import json
import os
import re
import sys
import urllib.error
import urllib.request

API = "https://api.github.com"

FIELD_PRIORITY = "Priority"
FIELD_STATUS = "Status"
STATUS_DONE = "Done"
PRIORITIES = [
    ("critical", "Critical", "P0 - Critical"),
    ("high", "High", "P1 - High"),
    ("medium", "Medium", "P2 - Medium"),
    ("low", "Low", "P3 - Low"),
]
SLOTS = ["major", "minor", "patch"]

MILESTONE_RE = re.compile(r"^HDF5 (\d+)\.(\d+)\.(\d+)$")
TAG_RE = re.compile(r"^(\d+)\.(\d+)\.(\d+)$")

ERROR_COLOR = "BF00FF"


class ProjectSchemaError(Exception):
    pass


class NoPrioritizedItems(Exception):
    pass


def parse_milestone(title):
    m = MILESTONE_RE.match(title or "")
    return tuple(int(x) for x in m.groups()) if m else None


def slot_of(version):
    _, minor, patch = version
    if patch:
        return "patch"
    return "minor" if minor else "major"


def fmt(version):
    return ".".join(str(x) for x in version)


def latest_release(releases):
    """Highest X.Y.Z tag among published releases, as (version, date)."""
    best = None
    for rel in releases:
        if rel.get("draft") or rel.get("prerelease"):
            continue
        m = TAG_RE.match(rel.get("tag_name", ""))
        if not m:
            continue
        version = tuple(int(x) for x in m.groups())
        if best is None or version > best[0]:
            best = (version, (rel.get("published_at") or "")[:10])
    return best


def select_targets(open_milestones, latest, overrides=None):
    """
    Pick the release tracked in each slot.

    The lowest open "HDF5 X.Y.Z" milestone of each kind that is newer than the
    latest release wins. A slot with no such milestone is None: nothing is
    scheduled there.
    """
    overrides = overrides or {}
    by_title = {m["title"]: m for m in open_milestones}
    base = latest[0] if latest else (0, 0, 0)

    candidates = {slot: [] for slot in SLOTS}
    for m in open_milestones:
        version = parse_milestone(m["title"])
        if version and version > base:
            candidates[slot_of(version)].append((version, m))

    targets = {}
    for slot in SLOTS:
        forced = overrides.get(slot)
        if forced and forced in by_title:
            m = by_title[forced]
            version = parse_milestone(forced)
            targets[slot] = {
                "version": fmt(version) if version else forced,
                "milestone": forced,
                "due": (m.get("due_on") or "")[:10],
            }
        elif candidates[slot]:
            version, m = min(candidates[slot], key=lambda c: c[0])
            targets[slot] = {
                "version": fmt(version),
                "milestone": m["title"],
                "due": (m.get("due_on") or "")[:10],
            }
        else:
            targets[slot] = None
    return targets


def tally(items, milestone):
    """Done/total per priority for the items in one milestone."""
    counts = {key: {"done": 0, "total": 0} for key, _, _ in PRIORITIES}
    value_to_key = {value: key for key, _, value in PRIORITIES}
    for item in items:
        if item["milestone"] != milestone:
            continue
        key = value_to_key.get(item["priority"])
        if key is None:
            continue
        counts[key]["total"] += 1
        if item["status"] == STATUS_DONE:
            counts[key]["done"] += 1
    return counts


def progress_color(done, total):
    pct = done * 100 // total
    if pct >= 90:
        return "brightgreen"
    if pct >= 60:
        return "yellow"
    if pct >= 40:
        return "orange"
    return "red"


def badge(label, message, color):
    return {"schemaVersion": 1, "label": label, "message": message, "color": color, "style": "flat-square"}


def version_badge(slot, targets):
    if targets is None:
        return badge(slot.capitalize(), "error", ERROR_COLOR)
    target = targets[slot]
    if target is None:
        return badge(slot.capitalize(), "not scheduled", "lightgrey")
    return badge(target["version"], f"due {target['due'] or 'TBD'}", "blue")


def priority_badge(label, count, scheduled=True):
    if not scheduled:
        return badge(label, "n/a", "lightgrey")
    if count is None:
        return badge(label, "error", ERROR_COLOR)
    done, total = count["done"], count["total"]
    if total == 0:
        return badge(label, "none", "lightgrey")
    return badge(label, f"{done}/{total} ({done * 100 // total}%)", progress_color(done, total))


def build_badges(repo_name, latest, targets, counts, keep_published=False):
    """
    Map gist filename to badge JSON. targets is None if milestones could not
    be read; counts lacks a slot whose items could not be counted. Such a slot
    gets error badges, or with keep_published no files, which leaves the
    badges already in the gist unchanged.
    """
    files = {}
    if latest is None:
        files[f"release-latest-{repo_name}.json"] = badge("Latest Release", "N/A", "lightgrey")
    else:
        version, date = latest
        files[f"release-latest-{repo_name}.json"] = badge("Latest Release", f"{fmt(version)} ({date})", "blue")

    for slot in SLOTS:
        files[f"release-{slot}-version-{repo_name}.json"] = version_badge(slot, targets)
        scheduled = targets is None or targets[slot] is not None
        slot_counts = counts.get(slot)
        if keep_published and scheduled and slot_counts is None:
            continue
        for key, label, _ in PRIORITIES:
            count = slot_counts[key] if slot_counts else None
            files[f"release-{slot}-{key}-{repo_name}.json"] = priority_badge(label, count, scheduled)
    return files


def item_field_value(node):
    kind = node.get("__typename")
    if kind == "ProjectV2ItemIssueFieldValue":
        return (node.get("issueFieldValue") or {}).get("value")
    if kind == "ProjectV2ItemFieldSingleSelectValue":
        return node.get("name")
    return None


def parse_project_page(project):
    """Return (field names, items) from one page of the project query."""
    names = {f.get("name") for f in project.get("fields", {}).get("nodes", []) if f.get("name")}
    items = []
    for node in project.get("items", {}).get("nodes", []):
        content = node.get("content") or {}
        if not content:
            continue
        values = {}
        for fv in node.get("fieldValues", {}).get("nodes", []):
            name = (fv.get("field") or {}).get("name")
            value = item_field_value(fv)
            if name and value is not None:
                values[name] = value
        items.append({
            "milestone": (content.get("milestone") or {}).get("title"),
            "priority": values.get(FIELD_PRIORITY),
            "status": values.get(FIELD_STATUS),
        })
    return names, items


PROJECT_QUERY = """
query($owner: String!, $number: Int!, $cursor: String) {
  organization(login: $owner) {
    projectV2(number: $number) {
      fields(first: 100) { nodes { ... on ProjectV2FieldCommon { name } } }
      items(first: 100, after: $cursor) {
        pageInfo { hasNextPage endCursor }
        nodes {
          fieldValues(first: 50) {
            nodes {
              __typename
              ... on ProjectV2ItemFieldSingleSelectValue {
                name
                field { ... on ProjectV2FieldCommon { name } }
              }
              ... on ProjectV2ItemIssueFieldValue {
                field { ... on ProjectV2FieldCommon { name } }
                issueFieldValue { ... on IssueFieldSingleSelectValue { value } }
              }
            }
          }
          content {
            ... on Issue { milestone { title } }
            ... on PullRequest { milestone { title } }
          }
        }
      }
    }
  }
}
"""


def request(token, method, url, body=None):
    data = json.dumps(body).encode() if body is not None else None
    req = urllib.request.Request(url, data=data, method=method)
    req.add_header("Accept", "application/vnd.github+json")
    req.add_header("User-Agent", "hdf5-release-progress")
    if token:
        req.add_header("Authorization", f"Bearer {token}")
    if data is not None:
        req.add_header("Content-Type", "application/json")
    with urllib.request.urlopen(req, timeout=60) as resp:
        return json.load(resp)


def fetch_project_items(token, owner, number):
    items, names, cursor = [], set(), None
    while True:
        result = request(token, "POST", f"{API}/graphql", {
            "query": PROJECT_QUERY,
            "variables": {"owner": owner, "number": number, "cursor": cursor},
        })
        if result.get("errors"):
            raise RuntimeError(f"GraphQL errors: {result['errors']}")
        project = ((result.get("data") or {}).get("organization") or {}).get("projectV2")
        if not project:
            raise RuntimeError(f"project {owner}/{number} not found or not readable")
        page_names, page_items = parse_project_page(project)
        names |= page_names
        items += page_items
        page = project["items"]["pageInfo"]
        if not page["hasNextPage"]:
            break
        cursor = page["endCursor"]

    missing = [f for f in (FIELD_PRIORITY, FIELD_STATUS) if f not in names]
    if missing:
        raise ProjectSchemaError(f"project has no field named {', '.join(missing)}")
    if not any(item["priority"] for item in items):
        raise NoPrioritizedItems(f"none of the {len(items)} readable project items has a {FIELD_PRIORITY}")
    return items


def write_summary(latest, targets, counts):
    lines = ["## Release progress", ""]
    lines.append(f"Latest release: {fmt(latest[0]) + ' (' + latest[1] + ')' if latest else 'N/A'}")
    lines.append("")
    if targets:
        lines.append("| | " + " | ".join(SLOTS) + " |")
        lines.append("|---" * (len(SLOTS) + 1) + "|")
        lines.append("| release | " + " | ".join(
            targets[s]["version"] if targets[s] else "not scheduled" for s in SLOTS) + " |")
        for key, label, _ in PRIORITIES:
            cells = []
            for s in SLOTS:
                c = counts.get(s)
                if not targets[s]:
                    cells.append("n/a")
                else:
                    cells.append(f"{c[key]['done']}/{c[key]['total']}" if c else "error")
            lines.append(f"| {label} | " + " | ".join(cells) + " |")
    text = "\n".join(lines) + "\n"
    print(text)
    path = os.getenv("GITHUB_STEP_SUMMARY")
    if path:
        with open(path, "a") as f:
            f.write(text)


def main(argv):
    dry_run = "--dry-run" in argv
    token = os.getenv("GITHUB_TOKEN")
    repo = os.getenv("GITHUB_REPOSITORY", "HDFGroup/hdf5")
    owner, repo_name = repo.split("/")
    project_number = int(os.getenv("GITHUB_PROJECT_NUMBER", "39"))
    overrides = {s: os.getenv(f"RELEASE_MILESTONE_{s.upper()}") for s in SLOTS}
    failed = False
    keep_published = False

    latest, targets, counts = None, None, {}
    try:
        releases = request(token, "GET", f"{API}/repos/{repo}/releases?per_page=100")
        latest = latest_release(releases)
        milestones = request(token, "GET", f"{API}/repos/{repo}/milestones?state=open&per_page=100")
        targets = select_targets(milestones, latest, overrides)
    except (urllib.error.URLError, ValueError) as e:
        print(f"::error::Could not read releases or milestones: {e}", file=sys.stderr)
        failed = True

    if targets:
        try:
            items = fetch_project_items(token, owner, project_number)
            for slot in SLOTS:
                if targets[slot]:
                    counts[slot] = tally(items, targets[slot]["milestone"])
        except NoPrioritizedItems as e:
            print(f"::error::Keeping the published priority badges: {e}", file=sys.stderr)
            keep_published = True
            failed = True
        except (urllib.error.URLError, ValueError, RuntimeError, ProjectSchemaError) as e:
            print(f"::error::Could not count project items: {e}", file=sys.stderr)
            counts = {}
            failed = True

    files = build_badges(repo_name, latest, targets, counts, keep_published)
    write_summary(latest, targets, counts)

    if dry_run:
        print(json.dumps(files, indent=2))
    else:
        gist_id = os.environ["GIST_ID"]
        payload = {"files": {name: {"content": json.dumps(b)} for name, b in files.items()}}
        try:
            request(token, "PATCH", f"{API}/gists/{gist_id}", payload)
        except urllib.error.URLError as e:
            print(f"::error::Gist update failed: {e}", file=sys.stderr)
            return 1

    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))

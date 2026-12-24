#!/usr/bin/env python3
"""Check the HDF5 packages in the OBS project isv:HDFGroup.

usage: obs-status.py LATEST_RELEASE

Prints a Markdown list of problems and exits with 1 if there are any. Exits
with 2 if there are none so far but some builds have not finished.
"""

import re
import sys
import time
import urllib.request
import xml.etree.ElementTree as ET

API = "https://api.opensuse.org/public"
PROJECT = "isv:HDFGroup"
SPECS = {"hdf5": "hdf5.spec", "hdf5-rpm": "hdf5-rpm.spec"}
BAD = {"failed", "unresolvable", "broken"}
SETTLED = BAD | {"succeeded", "disabled", "excluded", "locked"}
# Leap 15 has no openmpi5-devel.
KNOWN = {("hdf5:openmpi5", "15.6", "unresolvable"), ("hdf5:openmpi5", "15.7", "unresolvable")}


def get(path):
    for attempt in range(4):
        try:
            with urllib.request.urlopen(f"{API}/{path}", timeout=60) as reply:
                return reply.read().decode()
        except OSError:
            if attempt == 3:
                raise
            time.sleep(15 * (attempt + 1))


def key(version):
    return tuple(int(n) for n in version.split("."))


def check_builds(results):
    """Return the problems, and whether any build has not finished."""
    problems, pending, built = [], False, set()
    for result in ET.fromstring(results).iter("result"):
        repo, arch = result.get("repository"), result.get("arch")
        if result.get("code") == "broken":
            problems.append(f"- repository {repo} {arch}: broken")
        for status in result.iter("status"):
            package, code = status.get("package"), status.get("code")
            if result.get("dirty") == "true" or code not in SETTLED:
                pending = True
            if code == "succeeded":
                built.add(package.split(":")[0])
            if code in BAD and (package, repo, code) not in KNOWN:
                details = status.findtext("details") or ""
                problems.append(f"- `{package}` on {repo} {arch}: {code} {details}".rstrip())
    if not pending:
        problems += [f"- `{package}` has no successful build"
                     for package in (*SPECS, "hdf5-deb") if package not in built]
    return problems, pending


def packaged_versions():
    versions = {}
    for package, spec in SPECS.items():
        match = re.search(r"^Version:\s+([\d.]+)$", get(f"source/{PROJECT}/{package}/{spec}"), re.M)
        versions[package] = match and match.group(1)
    match = re.search(r'name="hdf5_([\d.]+)\+repack-[^"]*\.dsc"', get(f"source/{PROJECT}/hdf5-deb"))
    versions["hdf5-deb"] = match and match.group(1)
    return versions


def version_problems(versions, latest):
    return [f"- `{package}` is at {version or 'an unknown version'}, but the latest release is {latest}"
            for package, version in versions.items()
            if not version or key(version) < key(latest)]


def main():
    if len(sys.argv) != 2 or not re.fullmatch(r"\d+(\.\d+){2,3}", sys.argv[1]):
        sys.exit(__doc__)
    problems, pending = check_builds(get(f"build/{PROJECT}/_result"))
    problems = version_problems(packaged_versions(), sys.argv[1]) + problems
    if problems:
        print("\n".join(problems))
        sys.exit(1)
    if pending:
        print("Some builds have not finished.")
        sys.exit(2)
    print("All packages are up to date and built.")


if __name__ == "__main__":
    main()

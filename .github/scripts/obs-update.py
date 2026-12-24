#!/usr/bin/env python3
"""Update checkouts of the isv:HDFGroup OBS packages to a new HDF5 release.

usage: obs-update.py VERSION TARBALL CHECKOUT_DIR

CHECKOUT_DIR holds the hdf5, hdf5-rpm and hdf5-deb packages. Nothing is
committed. A package already at VERSION or newer is left alone.
Needs GNU tar (set TAR if it has another name) and patch.
"""

import hashlib
import os
import re
import shutil
import subprocess
import sys
import tempfile
from datetime import datetime, timezone
from pathlib import Path

TAR = os.environ.get("TAR", "tar")
WHO = "The HDF Group <help@hdfgroup.org>"
NOW = datetime.now(timezone.utc)


def run(*cmd, **kwargs):
    subprocess.run([str(c) for c in cmd], check=True, **kwargs)


def key(version):
    return tuple(int(n) for n in version.split("."))


def find(pattern, text, what):
    match = re.search(pattern, text, re.M)
    if not match:
        sys.exit(f"error: cannot find {what}")
    return match.group(1)


def sub_once(pattern, new, text, what):
    text, count = re.subn(pattern, lambda _: new, text, flags=re.M)
    if count != 1:
        sys.exit(f"error: expected one {what}, found {count}")
    return text


def check_soname(src, packaged, name):
    """The library version is part of the package names, which need manual edits."""
    values = dict(re.findall(r"^(LT_\w*VERS_(?:INTERFACE|AGE))\s*=\s*(\d+)",
                             (src / "config/lt_vers.am").read_text(), re.M))
    sonames = {k: int(v) - int(values[k.replace("INTERFACE", "AGE")])
               for k, v in values.items() if k.endswith("INTERFACE")}
    if not sonames or set(sonames.values()) != {int(packaged)}:
        sys.exit(f"error: {name} packages soname {packaged}, but the release has {sonames}; "
                 "update the OBS packages by hand")


def apply_patch(tree, patch):
    # Neither rpmbuild nor dpkg-source accepts fuzz by default.
    run("patch", "-p1", "-s", "-f", "-F0", "-d", tree, "-i", patch)


def update_rpm(pkg, spec_name, version, tarball, src):
    spec_path = pkg / spec_name
    spec = spec_path.read_text()
    old = find(r"^Version:\s+([\d.]+)$", spec, f"Version in {spec_name}")
    if key(old) >= key(version):
        print(f"{pkg.name}: already at {old}, skipped")
        return
    check_soname(src, find(r"^%(?:define sonum|global so_version)\s+(\d+)", spec, "soname"), spec_name)
    prefix = find(r"^(Version:\s+)[\d.]+$", spec, "Version")
    spec = sub_once(r"^Version:\s+[\d.]+$", prefix + version, spec, "Version line")

    changes = pkg / "hdf5.changes"
    if changes.exists():
        entry = (f"{'-' * 67}\n{NOW:%a %b %e %H:%M:%S UTC %Y} - {WHO}\n\n"
                 f"- Update to version {version}:\n"
                 "  * See release_docs/CHANGELOG.md for the full list of changes.\n\n")
        changes.write_text(entry + changes.read_text())
    else:
        entry = f"%changelog\n* {NOW:%a %b %d %Y} {WHO} - {version}-0\n- Update to {version}\n\n"
        spec = sub_once(r"^%changelog\n", entry, spec, "%changelog")

    with tempfile.TemporaryDirectory() as tmp:
        tree = Path(tmp) / "src"
        shutil.copytree(src, tree, symlinks=True)
        for patch in sorted(pkg.glob("*.patch")):
            apply_patch(tree, patch.resolve())

    spec_path.write_text(spec)
    (pkg / f"hdf5-{old}.tar.gz").unlink()
    shutil.copyfile(tarball, pkg / f"hdf5-{version}.tar.gz")
    print(f"{pkg.name}: {old} -> {version}")


def update_deb(pkg, version, tarball, src):
    dscs = list(pkg.glob("*.dsc"))
    if len(dscs) != 1:
        sys.exit(f"error: expected one .dsc in {pkg.name}, found {len(dscs)}")
    dsc = dscs[0].read_text()
    old_full = find(r"^Version: (\S+)$", dsc, "Version in the .dsc")
    old = find(r"^([\d.]+)\+repack-", old_full, "upstream version in the .dsc")
    if key(old) >= key(version):
        print(f"{pkg.name}: already at {old}, skipped")
        return
    check_soname(src, find(r"^Binary:.*\blibhdf5-(\d+)\b", dsc, "soname"), dscs[0].name)
    full = f"{version}+repack-0hdfgroup1"
    sha256 = hashlib.sha256(tarball.read_bytes()).hexdigest()

    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        run(TAR, "-xJf", pkg / f"hdf5_{old_full}.debian.tar.xz", "-C", tmp)
        debian = tmp / "debian"
        changelog = debian / "changelog"
        changelog.write_text(
            f"hdf5 ({full}) unstable; urgency=medium\n\n"
            f"  * HDF Group build of the HDF5 {version} release, repacked from the official\n"
            f"    hdf5-{version}.tar.gz (sha256 {sha256})\n\n"
            f" -- {WHO}  {NOW:%a, %d %b %Y %H:%M:%S +0000}\n\n" + changelog.read_text())

        # Same steps as debian/orig-tar.sh.
        name = f"hdf5-{version}+repack"
        tree = tmp / name
        tree.mkdir()
        plain = tmp / "orig.tar"
        run(TAR, "-cf", plain, "-X", debian / "orig-tar.exclude", "-C", src.parent, src.name)
        run(TAR, "-xf", plain, "-C", tree, "--strip-components=1")
        run("find", tree, "-type", "d", "-empty", "-delete")

        owner = ("--owner=root:0", "--group=root:0", "--sort=name")
        orig = pkg / f"hdf5_{version}+repack.orig.tar.gz"
        packaging = pkg / f"hdf5_{full}.debian.tar.xz"
        run(TAR, "-c", *owner, "-I", "gzip -9n", "-f", orig, "-C", tmp, name)
        run(TAR, "-c", *owner, "-I", "xz -9e", "-f", packaging, "-C", tmp, "debian")

        for line in (debian / "patches/series").read_text().splitlines():
            patch = line.split("#")[0].split()
            if patch:
                apply_patch(tree, debian / "patches" / patch[0])

    head = dsc[:dsc.index("Checksums-Sha1:")].replace(f"Version: {old_full}", f"Version: {full}")
    for title, algorithm in (("Checksums-Sha1", "sha1"), ("Checksums-Sha256", "sha256"), ("Files", "md5")):
        head += title + ":\n"
        for path in (orig, packaging):
            digest = hashlib.new(algorithm, path.read_bytes()).hexdigest()
            head += f" {digest} {path.stat().st_size} {path.name}\n"

    dscs[0].unlink()
    (pkg / f"hdf5_{old_full}.debian.tar.xz").unlink()
    (pkg / f"hdf5_{old}+repack.orig.tar.gz").unlink()
    (pkg / f"hdf5_{full}.dsc").write_text(head)
    print(f"{pkg.name}: {old_full} -> {full}")


def main():
    if len(sys.argv) != 4:
        sys.exit(__doc__)
    version, tarball, checkout = sys.argv[1], Path(sys.argv[2]).resolve(), Path(sys.argv[3])
    if not re.fullmatch(r"\d+(\.\d+){2,3}", version):
        sys.exit(f"error: not a release version: {version}")
    with tempfile.TemporaryDirectory() as tmp:
        run(TAR, "-xzf", tarball, "-C", tmp)
        src = Path(tmp) / f"hdf5-{version}"
        update_rpm(checkout / "hdf5", "hdf5.spec", version, tarball, src)
        update_rpm(checkout / "hdf5-rpm", "hdf5-rpm.spec", version, tarball, src)
        update_deb(checkout / "hdf5-deb", version, tarball, src)


if __name__ == "__main__":
    main()

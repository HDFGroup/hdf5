# Changelog fragments

Do not edit the entries in `release_docs/CHANGELOG.md` directly. Each pull
request describes its change in a new file in this directory, called a
*fragment*. Because every pull request adds its own file, pull requests no
longer conflict with each other over `CHANGELOG.md`.

[towncrier](https://towncrier.readthedocs.io/) assembles the fragments into
`CHANGELOG.md`, between the `towncrier release notes start` and
`towncrier release notes end` markers, when snapshot and release tarballs are
built. The release workflow also commits the assembled `CHANGELOG.md` to the
release branch. In `develop` the block holds only a placeholder. The rest of
`CHANGELOG.md` (Executive Summary, Platforms Tested, Known Problems) is still
maintained by hand.

Contributors only add a Markdown file; towncrier is not needed to write one.

Note!  Several more specific CHANGELOG headings have been consolidated into 
corresponding general headings.  The fragment for entries that may have
appeared under the heading in the first column should go in the directory
in the second column, and will appear under the heading in the third column.  

    High-Level APIs          ==>  hl               High-Level Library
    C Packet Table API       ==>  hl               High-Level Library
    Fortran API              ==>  fortran          Fortran Library
    Fortran High-Level APIs  ==>  fortran          Fortran Library
    F90 APIs                 ==>  fortran          Fortran Library
    C++ APIs                 ==>  cxx              C++ Library
    Performance              ==>  the affected component

## Where a fragment goes

```
release_docs/changes/<component>/<issue#>.<type>.md
```

`<component>` is one of:

| Directory       | Rendered heading   |
|-----------------|--------------------|
| `configuration` | Configuration      |
| `library`       | Library            |
| `parallel`      | Parallel Library   |
| `fortran`       | Fortran Library    |
| `cxx`           | C++ Library        |
| `java`          | Java Library       |
| `hl`            | High-Level Library |
| `tools`         | Tools              |
| `documentation` | Documentation      |
| `testing`       | Testing            |

`<type>` is one of:

| Type          | Rendered section                          |
|---------------|-------------------------------------------|
| `breaking`    | Breaking Changes                          |
| `deprecation` | Deprecations                              |
| `feature`     | New Features & Improvements               |
| `bugfix`      | Bug Fixes                                 |
| `platform`    | Support for new platforms and languages   |

The sections, then the components within each section, are listed in the
order of these tables. Only components with entries get a heading.

## Naming a fragment

* `<issue#>.<type>.md`, using the number of the GitHub issue the change
  addresses, e.g. `library/6757.bugfix.md` (no leading 0s). The issue number
  is known before the pull request is opened, so the file never needs to be
  renamed.
* `+<branch-name>.<type>.md` when there is no issue, e.g.
  `library/+btree2-node-nrec-bound.bugfix.md`. Replace any `/` in the branch
  name with `-`.
* `<issue#>.<type>.2.md`, `.3.md`, ... for a second or third fragment for the
  same issue and type.

Within a component, entries are listed by issue number, followed by the
fragments without one.

## What a fragment contains

The text that would previously have been added to `CHANGELOG.md`, exactly as
it should appear. Feature, bug fix and deprecation fragments start with a
`### ` title. Do not use `#` or `##` headings, which belong to the generated
sections. Example, `library/6655.bugfix.md`:

```markdown
### Fixed an assertion failure when a filter pipeline contains `H5Z_MAX_NFILTERS` filters

   An `assert()` in the internal function `H5Z_pipeline()` caused a crash in debug
   builds of the library when a filter pipeline contained exactly `H5Z_MAX_NFILTERS`
   filters. ...

   Fixes GitHub issue #6655
```

A change that needs entries in more than one section, such as a feature that
is also a breaking change, gets one fragment of each type.

## Checking a fragment

The "Changelog" check on each pull request fails when:

* a file under `release_docs/changes/` is not in a known component directory
  or does not follow the naming rules above,
* the pull request adds no fragment, or
* the pull request edits the generated block of `CHANGELOG.md` (resetting it
  to the placeholder in `develop` after a release is allowed).

Pull requests that need no changelog entry (CI, test-only or other internal
changes) can be given the `skip-changelog` label by a maintainer. The label
only removes the requirement to add a fragment; the other two checks still
apply.

The check does not require a fragment from a pull request that changes
CHANGELOG.md, because towncrier skips its check in that case. Editing the
hand-written sections (Executive Summary, Platforms Tested, Known Problems)
needs no fragment. But if the same pull request also changes code, the
check will not catch a missing fragment for that change, so reviewers
should confirm one was added.


To see the rendered entries locally (optional):

```
pip install towncrier
towncrier build --config release_docs/towncrier.toml --draft --version X.Y.Z
```

## At release time

The release workflow assembles the entries and commits `CHANGELOG.md` to the
release branch. When the release is done, the released fragments are deleted
from the release branch and from `develop` (keep this README), and the
placeholder is restored. See `release_docs/RELEASE_PROCESS.md`.

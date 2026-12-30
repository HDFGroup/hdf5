# Release Process

## Objective:
Release a new version of HDF software, which corrects defects, adds functionality, improves
maintainability, and/or ports it to new operational environments.

## Description (General):
At regularly scheduled intervals throughout each year, The HDF Group releases a new version of each
of its maintained/core software products and corresponding documentation set. This is referred to as
a maintenance release. The main purpose of a maintenance release is to address defects reported
against previous releases of the software, to port the software to new operating environments, and
to improve maintainability by way of refactoring code and improving documentation. A maintenance
release may also include new functionality in any of the product's components.

Depending on the software being released, there may be specific guidelines that are followed or
steps that are performed in addition to the 'standard' maintenance release procedure - in such a
case, product-specific tabs are provided within the page to view information specific to only that
product.

## Description (HDF5):
Twice each year, The HDF Group releases a new version of the HDF5 C, C++, and Fortran libraries and
command line utilities and associated documentation set. This is referred to as a maintenance
release of HDF5. The main purpose of a maintenance release is to address defects reported against
previous releases of the software, to port HDF5 to new operating environments, and to improve
maintainability by way of refactoring code and improving documentation. A maintenance release may
also include new functionality in the C, C++, and Fortran libraries and/or command line utilities if
requested and/or funded by the user community and/or The HDF Group's customers. The new features
included in a maintenance release expand the feature set only and do not change the HDF5 file
format, with the exception of addressing critical defects that corrupt data.

Maintenance releases are always backward compatible with regards to the HDF5 file format, meaning
that:

- New libraries and command line utilities can access HDF5 files created by the previous versions of
  the libraries.

Maintenance releases are always forward compatible with regards to the HDF5 file format, meaning
that:

- HDF5 libraries and command line utilities can access files created by future maintenance versions
  of the library.

Note that maintenance releases are NOT guaranteed to be interface-compatible, meaning that, on
occasion, application source code will need updated and re-compiled against a new maintenance
release when the interface changes. Interface changes are only made when absolutely necessary as
deemed by the HDF5 product manager(s), and interface compatibility reports are published with each
release to inform customers and users of any incompatibilities in the interface.

For more information on the HDF5 versioning and backward and forward compatibility issues, see
[HDF5 Version Numbers and Branch Strategy][u11] on GitHub and [API Compatibility Macros][u10] on the
public website.

## Participants:
- Product Manager — The individual responsible for the overall direction and development of a
  software product at The HDF Group.
- Release Manager — The individual responsible for coordinating and overseeing the activities
  specific to releasing a software product at The HDF Group.
- Software Developer — An individual or group responsible for performing maintenance on supported
  HDF software.
- Software Tester — An individual responsible for identifying, implementing, and conducting tests of
  software code, modules, packages, executables, and/or release binaries.
- Test Automation Team — A team at The HDF Group responsible for overseeing the daily automated
  regression tests of software maintained by the company's Sustaining Engineering program.

## Tasks:

### 1. Plan Maintenance Release (Product Manager | Release Manager)

### 2. Perform Software Maintenance (Software Developers | Product Manager | Release Manager)

> [!IMPORTANT]
> When merging multiple commits from develop to a release branch in a single PR, use
"Rebase and merge" instead of "Squash and merge" so that commit information isn't lost.

### 3. Prepare HDF5 release branch (Release Manager)
1. Create the release branch following the `hdf5_<version>` branch name convention
   (e.g., `hdf5_2_3_1`)
2. Update the release branch versions
    - Edit [src/H5public.h][u9] to update version defines: `H5_VERS_MAJOR`, `H5_VERS_MINOR`,
      `H5_VERS_RELEASE`, `H5_VERS_SUBRELEASE`
    - Update `PREVIOUS_VER` in `docs/doxygen/Doxyfile.in`
    - Search for previous version number to find any missed instances that need manual updating
    - Commit changes so version bump is separate from other changes
3. Update `config/CacheURLs.cmake` and `CMakePresets.json` to point to the HDF5 plugins release branch
   and location of where the released source .tgz will be
    - `config/CacheURLs.cmake`
      - Update `HDF5_FILTER_PLUGINS_GIT_TAG` to have the value `release/<version>` (e.g., `release/2_3_1`),
        following the HDF5 plugins release branch name convention
      - Update `HDF5_FILTER_PLUGINS_TGZ_ORIGPATH` to have the value
        `https://github.com/HDFGroup/hdf5_plugins/releases/download/<version>`
        (e.g., `https://github.com/HDFGroup/hdf5_plugins/releases/download/2.3.1` for an HDF5 2.3.1 release)
      - Update `HDF5_FILTER_PLUGINS_TGZ_NAME` to have the value `hdf5_plugins-<version>.tar.gz`
        (e.g., `hdf5_plugins-2.3.1.tar.gz` for an HDF5 2.3.1 release)
    - `CMakePresets.json` - under the `ci-PluginsVars` entry:
      - Update `H5PL_ALLOW_EXTERNAL_SUPPORT` to have the value `GIT`
      - Update `HDF5_FILTER_PLUGINS_GIT_TAG` to have the value `release/<version>` (e.g., `release/2_3_1`),
        following the HDF5 plugins release branch name convention
      - Update `HDF5_FILTER_PLUGINS_TGZ_ORIGPATH` to have the value
        `https://github.com/HDFGroup/hdf5_plugins/releases/download/<version>`
        (e.g., `https://github.com/HDFGroup/hdf5_plugins/releases/download/2.3.1` for an HDF5 2.3.1 release)
      - Update `HDF5_FILTER_PLUGINS_TGZ_NAME` to have the value `hdf5_plugins-<version>.tar.gz`
        (e.g., `hdf5_plugins-2.3.1.tar.gz` for an HDF5 2.3.1 release)
    - Commit changes
4. If the release branch was created from an existing tag (such as a patch release to a previous
   major or minor release), clear `CHANGELOG.md` of any existing entries: delete the fragments under
   `release_docs/changes` that were already released, and restore the placeholder line from `develop`
   between the `towncrier release notes start` and `end` markers. Keep `release_docs/changes/README.md`
   and the markers.
5. Open a PR to the `hdf5_<version>` branch or commit the changes directly

### 4. Prepare HDF5 plugins release branch (Release Manager)
1. Create the release branch following the `release/<version>` branch name convention
   (e.g., `release/2_3_1`)
2. Update the release branch versions
    - Currently scattered; see https://github.com/HDFGroup/hdf5_plugins/pull/312 for reference
    - Commit changes so version bump is separate from other changes
3. Update `config/CacheURLs.cmake` and `CMakePresets.json`
    - `config/CacheURLs.cmake`
      - Update `H5PL_GIT_BRANCH` to have the value `<version>` (e.g., `2.3.1`)
      - Update `H5PL_TGZ_ORIGPATH` to have the value
        `https://github.com/HDFGroup/hdf5_plugins/releases/download/<version>`
        (e.g., `https://github.com/HDFGroup/hdf5_plugins/releases/download/2.3.1` for an HDF5 2.3.1 release)
      - Update `H5PL_TGZ_NAME` to have the value `hdf5_plugins-<version>.tar.gz`
        (e.g., `hdf5_plugins-2.3.1.tar.gz` for an HDF5 2.3.1 release)
      - Check for any updated versions of plugins that should go into this release
    - `CMakePresets.json` - under the `ci-base-plugins` entry:
      - Update `PLUGIN_TGZ_NAME` to have the value `hdf5_plugins-<version>.tar.gz`
        (e.g., `hdf5_plugins-2.3.1.tar.gz` for an HDF5 2.3.1 release)
      - Check for any updated versions of plugins that should go into this release
4. Finalize and commit changes for release (cherry-pick, merge, etc.)
5. Open a PR to the `release/<version>` branch or commit the changes directly

### 5. Prepare an HDF5 release snapshot for HDF5 plugins to use (Release Manager)
1. Run HDF5's `release.yml` workflow with the following inputs:
    - "Use workflow from" - release branch
    - "Release version tag" - `snapshot` (Default)
    - Leave "Deploy artifacts to Maven repository" unchecked
2. Check the release workflow annotations for errors after it has finished

### 6. Create HDF5 plugins draft release (Product Manager | Release Manager)
1. Run the HDF5 plugins `release.yml` workflow with the following inputs:
    - "Use workflow from" - release branch
    - "Release hdf5 version tag" - `snapshot` (Default)
    - "Release version tag" - `<version>` (e.g., `2.3.1`)
    - Defaults for the remaining inputs
2. Check the release workflow annotations for errors after it has finished

### 7. Test HDF5 plugins draft release assets (Release Manager | Test Automation Team)

### 8. Release HDF5 plugins (Product Manager | Release Manager)
1. Edit the draft release
    - Make sure the tag, target and release title are correct; target usually needs edited to point
      to release branch and title currently needs manual updating (copy-paste previous release title)
    - Set the previous release tag and click "Generate release notes"
    - Clean up the generated release notes
2. Perform final review and publish release

### 9. Make final changes for HDF5 release (Release Manager | Product Manager)
1. Under the `ci-PluginsVars` entry in `CMakePresets.json`, update `H5PL_ALLOW_EXTERNAL_SUPPORT` to have
   the value `TGZ`
2. Update `HDF5_FILTER_PLUGINS_GIT_TAG` in `config/CacheURLs.cmake` and `CMakePresets.json` to have the
   value `<version>` (e.g., `2.3.1`) instead of `release/<version>`

> [!NOTE]
> Release branches may be deleted after a release is published, so this step is needed to ensure
> that the URL used for downloading plugins remains valid.

3. Check the versions in `config/CacheURLs.cmake` and update any as needed
4. Once all source changes have been finalized, verify interface additions, changes, and removals,
   and update the .so version numbers in [config/lt_vers.am][u8] according to
   [libtool's library interface version](https://www.gnu.org/software/libtool/manual/libtool.html#Versioning)
    - See [Updating version info (Libtool)](https://www.gnu.org/software/libtool/manual/html_node/Updating-version-info.html#Updating-version-info) for rules to help update library version numbers.
5. Merge changes to the release-specific information pages
6. Update version numbers and the "released on" date in the [CHANGELOG.md][u1]
7. Verify that [API Compatibility Macros][u10] are up to date for the release version.
8. Perform a final review of release notes and ensure that any new changes made to the source, any
   new known issues discovered, any CVEs fixed and any additional tests run have been reflected in
   the [CHANGELOG.md][u1] and other appropriate in-source documentation files (INSTALL_*, etc.).
    - For each previously authored KNOWN ISSUE in the [CHANGELOG.md][u1], if the issue has been
      resolved or can no longer be confirmed, remove the issue from the [CHANGELOG.md][u1]
    - Document any new known issues at the top of the list
    - The entries in the Breaking Changes, Deprecations, New Features & Improvements, Bug Fixes and
      Support for new platforms sections are assembled by [towncrier](https://towncrier.readthedocs.io/)
      from the fragments in [release_docs/changes][u12]. Correct an entry by editing its fragment, not
      `CHANGELOG.md`. Review the entries in the `CHANGELOG.md` of the latest snapshot tarball, or locally
      with `towncrier build --config release_docs/towncrier.toml --draft --version X.Y.Z`. The
      Executive Summary, Platforms Tested and Known Problems sections are edited directly.
9. Review and update, if needed, the [README][u2] and [LICENSE][u3] files.
10. Review and update all INSTALL_* files in [docs][u4], if needed.
    - [INSTALL][u5] should be general info and not require extensive changes
    - [INSTALL_CMake.md][u7] are the instructions for building under CMake.

### 10. Create HDF5 draft release (Release Manager)
1. Run the HDF5 `release.yml` workflow with the following inputs:
    - "Use workflow from" - release branch
    - "Release version tag" - `<version>` (e.g., `2.3.1`)
    - Check the box for "Deploy artifacts to Maven repository"
    - Defaults for the remaining inputs
    - The workflow assembles `CHANGELOG.md` from the fragments and commits it to the release branch
      before building the release tarballs
2. Check the release workflow annotations for errors after it has finished

### 11. Test HDF5 draft release assets (Test Automation Team | Release Manager | Project Leads)
1. Test installation and general usage of binary installers and compressed image binaries
    - Inspect text documents for correct versions, names, links, etc.
    - Inspect the doxygen files in the `share/doc/HDF5/html` (Linux/MacOS) or `html` (Windows) directory
      (start at `index.html`)
    - Verify that HDF5 library version has been updated from the previous release according to
      [HDF5 versioning policy][u11], consistent with semantic versioning rules.
2. Test examples in `HDF5Examples` folder
    - Follow the instructions in the `Using_CMake.txt` file under the `share/HDF5Examples` (Linux/MacOS) or
      `HDF5Examples` (Windows) directory
3. Check the generated ABI reports
4. If issues are encountered, decide whether to resolve the issue for this release or simply
   document it as a known issue in the release's [CHANGELOG.md][u1].
5. If issues are encountered or other changes need to be made (including documenting new known
   issues), delete the draft release and the Maven GitHub packages that were deployed
   (`Package settings` -> `Manage Versions`), and start over from the previous section after making changes

### 12. Release HDF5 (Product Manager | Release Manager)
1. Edit the draft release
    - Make sure the tag, target and release title are correct
    - Remove any "Executive Summary" sections in the Release notes which are empty
    - Copy over the "Linux packages" and asset table section from a previous release and update as necessary
2. Perform final review and publish release

### 13. Perform post-release tasks (Release Manager)
1. Close the release milestone
    - Move all unresolved milestone issues to the next release version in GitHub.
2. Merge changes to the release-specific information pages to HDF5 develop
3. Update the value of HDF5 develop's `PREVIOUS_VER` in `docs/doxygen/Doxyfile.in` if needed
4. Run the `daily-schedule.yml` workflow to update the online documentation
5. Update the `release_docs/HISTORY-XXX.md` file in HDF5 develop with the contents of the
   release's [CHANGELOG.md][u1]
6. Delete the released fragments from HDF5 develop through a pull request with the `skip-changelog`
   label, so they are not listed again in the next release, and update the version number and
   hand-written sections of the [CHANGELOG.md][u1] if needed. Fragments backported to the release
   branch have the same names as in develop and are deleted too.
    - `$ git fetch origin`
    - `$ git checkout -b remove-X.Y.Z-fragments origin/develop`
    - `$ git ls-tree -r --name-only origin/hdf5_X_Y_Z -- release_docs/changes | grep -v '/README.md$' | xargs -r git rm --ignore-unmatch`
    - `$ git commit -m "Remove the changelog fragments released in X.Y.Z"`
7. Publish any security advisories fixed
8. Update the Linux packages in the [`isv:HDFGroup`](https://build.opensuse.org/project/show/isv:HDFGroup)
   project on the openSUSE Build Service.
    - Changing the release status to Release starts `obs-release.yml`, which updates the openSUSE,
      Fedora/RHEL and Debian/Ubuntu `hdf5` packages and starts the builds. It needs to be on the release
      branch; otherwise run it by hand from `develop`. It opens an issue if it fails.
    - If the library version (soname) changed, the workflow stops and the packages have to be updated by hand.
    - If the release adds or removes library symbols, regenerate the Debian symbols files as
      described in `debian/README.source`. With GCC 13 or newer (Debian 13, Ubuntu 24.04 and later), the build
      fails if a listed symbol is missing or listed under the wrong library. This may only show up in the next
      release, because the check skips symbols first listed for the version being built. New symbols that are
      not listed only cause a warning.
    - Confirm that every build passes on every repository. OBS publishes the packages of each repository on its
      own when its builds finish. `obs-status.yml` checks daily and opens an issue if there is a problem.
    - Update [`docs/INSTALL_Linux_Packages.md`](../docs/INSTALL_Linux_Packages.md) only if a distribution
      release was added or dropped.

### 14. Conduct release retrospective (Release Manager)
1. Schedule time and solicit comments from retrospective
2. Identify issues and document them


[u1]: https://github.com/HDFGroup/hdf5/blob/develop/release_docs/CHANGELOG.md
[u2]: https://github.com/HDFGroup/hdf5/blob/develop/README.md
[u3]: https://github.com/HDFGroup/hdf5/blob/develop/LICENSE
[u4]: https://github.com/HDFGroup/hdf5/blob/develop/docs
[u5]: https://github.com/HDFGroup/hdf5/blob/develop/docs/INSTALL.md
[u7]: https://github.com/HDFGroup/hdf5/blob/develop/docs/INSTALL_CMake.md
[u8]: https://github.com/HDFGroup/hdf5/blob/develop/config/lt_vers.am
[u9]: https://github.com/HDFGroup/hdf5/blob/develop/src/H5public.h
[u10]: https://support.hdfgroup.org/documentation/hdf5/latest/api-compat-macros.html
[u11]: https://github.com/HDFGroup/hdf5/wiki/HDF5-Version-Numbers-and-Branch-Strategy
[u12]: https://github.com/HDFGroup/hdf5/blob/develop/release_docs/changes/README.md

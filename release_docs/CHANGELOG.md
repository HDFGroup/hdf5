v2.4.0 --- November X , 2026

# 🔺 HDF5 Changelog
All notable changes to this project will be documented in this file. This document describes the differences between this release and the previous
HDF5 release, platforms tested, and known problems in this release.

For releases prior to version 2.0.0, please see the release.txt file and for more details check the HISTORY*.txt files in the HDF5 source.

# 🔗 Quick Links
* [HDF5 documentation](https://support.hdfgroup.org/documentation/hdf5/latest/)
* [Official HDF5 releases](https://support.hdfgroup.org/downloads/index.html)
* [Changes from Release to Release and New Features in the HDF5-2.x.y](https://support.hdfgroup.org/releases/hdf5/documentation/release_specific_info.md)
* [Getting help, questions, or comments](https://github.com/HDFGroup/hdf5#help-and-support)

## 📖 Contents
* [Executive Summary](CHANGELOG.md#execsummary)
* [Breaking Changes](CHANGELOG.md#%EF%B8%8F-breaking-changes)
* [Deprecations](CHANGELOG.md#-deprecations)
* [New Features & Improvements](CHANGELOG.md#-new-features--improvements)
* [Bug Fixes](CHANGELOG.md#-bug-fixes)
* [Support for new platforms and languages](CHANGELOG.md#-support-for-new-platforms-and-languages)
* [Platforms Tested](CHANGELOG.md#%EF%B8%8F-platforms-tested)
* [Known Problems](CHANGELOG.md#-known-problems)

# 🔆 Executive Summary: HDF5 Version 2.4.0

## Performance Enhancements:

## Significant Advancements:

## Enhanced Features:

## Java Enhancements:

## Acknowledgements:

We would like to thank the many HDF5 community members who contributed to this release of HDF5.

# ⚠️ Breaking Changes

# 🪦 Deprecations

# 🚀 New Features & Improvements

### Added a Linux ARM64 binary that runs on glibc 2.28 and newer

   Releases now also carry `hdf5-<version>-linux-aarch64_gcc.tar.gz`, the ARM64 (aarch64)
   counterpart of `hdf5-<version>-linux-x86_64_gcc.tar.gz`. It is built the same way, in an
   AlmaLinux 8 container with gcc-toolset-14, natively on an ARM64 runner, and has the same
   **glibc 2.28** requirement, which CI checks just as it does for x86_64.

## Configuration

## Library

## Parallel Library

## Fortran Library

## C++ Library

## Java Library

## Tools

## High-Level APIs

## C Packet Table API

## Internal header file

## Documentation

### Added instructions for the HDF Group's Linux package repositories

   The HDF Group publishes HDF5 packages for openSUSE, Fedora, RHEL-compatible distributions
   (AlmaLinux, Rocky, RHEL), Debian and Ubuntu through the openSUSE Build Service. They
   replace the distribution's HDF5 with the current release and keep programs built against
   the distribution's HDF5 working. [INSTALL_Linux_Packages.md](https://github.com/HDFGroup/hdf5/blob/develop/docs/INSTALL_Linux_Packages.md)
   explains how to add the repositories, verify the signing key, and upgrade or install.

# 🪲 Bug Fixes

## Library

### Fixed a heap buffer overflow in the N-bit and scale-offset filters

   The N-bit and scale-offset filters assume their input is exactly the size of a full
   chunk, which is only true when they are the first filter in the pipeline. If another
   filter, such as deflate, ran before them, the smaller buffer they received was
   overread or overwritten when the chunk was written, because the only check was an
   `assert()` that is compiled out of release builds. The filters now return an error
   in that case, which makes the pipeline skip them (they are optional filters) and
   store the chunk without them.

### Fixed an assertion failure when a filter pipeline contains `H5Z_MAX_NFILTERS` filters

   An `assert()` in the internal function `H5Z_pipeline()` caused a crash in debug builds
   of the library when a filter pipeline contained exactly `H5Z_MAX_NFILTERS` filters. The
   HDF5 file format specification documents that 32, the number which `H5Z_MAX_NFILTERS` is
   currently mapped to, is the maximum number of filters that a filter pipeline can contain,
   so the `assert()` has been fixed for this case.

   Fixes GitHub issue #6655

### ROS3 VFD now reads an alternate endpoint URL from the AWS configuration file

   The ROS3 VFD resolved an alternate S3 endpoint URL only from a file access
   property list or from the `AWS_ENDPOINT_URL_S3` and `AWS_ENDPOINT_URL`
   environment variables. An `endpoint_url` setting in the shared AWS configuration
   file (`~/.aws/config`) was ignored, even though the AWS CLI and the AWS SDKs
   honor it, so a configuration that worked with other AWS tooling was inactive
   under the ROS3 VFD.

   The VFD now follows the AWS specified order when parsing for the `endpoint_url`
   entry under the `s3` key of the `[services ...]` section named by the active
   profile, followed by the `endpoint_url` entry of the profile itself. A file
   access property list and the two environment variables continue to take
   precedence, in that order.

   Note that this changes where requests are sent for an application that has an
   `endpoint_url` configured in the AWS configuration file but the ROS3 VFD ignored
   it until now. Setting the `AWS_IGNORE_CONFIGURED_ENDPOINT_URLS` environment
   variable, or the `ignore_configured_endpoint_urls` entry of the active profile,
   to "true" restores the previous behavior by suppressing every endpoint source
   except the file access property list.

   Fixes GitHub issue #6739

### Fixed crashes when using variable-length data after closing another handle of the same dataset

   A dataset's datatype is shared by all open handles of the dataset, and its
   variable-length types refer to the file of the handle that opened the dataset first.
   After that file handle was closed, other handles of the same dataset, e.g., from
   opening the same file twice, still converted variable-length data with the closed
   file, which crashed in `H5F_addr_decode()`. `H5T_patch_vlen_file()` repaired the file
   only for a variable-length type at the top level of the datatype, and only when reading
   or writing data, but not for variable-length types nested in compound or array types,
   or when converting a variable-length fill value in `H5Dget_create_plist()` or while
   initializing storage, e.g., in `H5Dset_extent()`. Opening a netCDF-4 file with string
   variables calls `H5Dget_create_plist()`, so this crashed netCDF-C and netCDF4-python
   when a file was opened again after closing one of several handles to it.
   `H5T_patch_vlen_file()` now repairs nested variable-length types as well, and is also
   called before converting fill values.

   Fixes GitHub issue #6721

### Fixed set_local and filter callbacks being called for filters whose can_apply callback returns false

   Fixed library to no longer execute the set_local and filter callbacks when an optional
   filter plugin's can_apply callback returned false, to match the documented behavior.

### Removed max cache entry size assertion

   Removed H5C_MAX_ENTRY_SIZE which caused an assertion to fail if a metadata cache entry
   was larger than 32 MiB. This was meant to detect corruption, not actually impose a
   limit on the maximum size of a metadata cache entry. This can cause assertion failures
   in legitimate use cases. While we could simply increase the size, there are already
   checks for a cache entry that is too big to fit in the file, and an assertion is
   inappropriate to check for file corruption, so this check has been removed.

### Fixed H5Pmodify_filter() writing past the filter pipeline for a filter not in it

   `H5Pmodify_filter()` returned success when the requested filter was not in the pipeline, and wrote the new flags and client data into the slot one past the last used entry. When the pipeline already held `H5Z_MAX_NFILTERS` filters, that write went past the end of the filter array, and client data longer than `H5Z_COMMON_CD_VALUES` leaked its allocation. `H5Pmodify_filter()` now fails with "filter not in pipeline" in this case.

### Stopped exporting the built-in filter class structs

   The class structs of the built-in filters (H5Z_DEFLATE, H5Z_SHUFFLE, H5Z_FLETCHER32,
   H5Z_NBIT, H5Z_SCALEOFFSET, and H5Z_SZIP) were exported from the shared library. Filter
   plugins built from a copy of HDF5's filter source, such as netCDF-C's deflate, shuffle,
   and fletcher32 plugins, define globals with the same names, and on ELF platforms the
   plugin's references to its own struct were resolved to the library's copy instead. The
   structs are now static to their source files, so a plugin always uses its own.

### Fixed out-of-bounds reads when a filtered chunk is shorter than its filter header

   The scaleoffset and szip filters each store a fixed-size header in front of the chunk data: a 21-byte parameter block for scaleoffset and a 4-byte uncompressed-length header for szip. On read, each one subtracted that fixed size from the chunk length without first checking that the chunk was at least that long. A truncated or corrupted chunk record made the subtraction wrap around, so both filters read far past the end of the chunk buffer. Its bounds checks also measured the chunk buffer's allocated size, which the library deliberately sizes to hold the larger unfiltered chunk, so a truncated chunk could still decompress out of the uninitialized remainder of that allocation. Both filters now reject any chunk shorter than their own header, and scaleoffset validates every read against the number of bytes actually stored for the chunk rather than the size of the buffer holding them. The fletcher32 filter now also rejects a chunk that holds only its 4-byte checksum and no data, which previously reached the checksum routine with a length of zero.

   Fixes CVE-2026-120754 and CVE-2026-120755

### Fixed a heap buffer over-read in scale-offset decode

   The scale-offset filter's decode path used the size computed from the user's filter
   parameters for the decompressed output without checking it against the actual
   compressed chunk. This caused a heap out-of-bound read when encountered a malformed
   file. The issue is now fixed with bound guards.

   Fixes CVE-2026-19029

### Fixed a deadlock in the ROS3 VFD on Windows

A virtual dataset mapping can select elements outside the extent of its source
dataset: the source selection can be made that way, the source dataset can
shrink after the mapping is created, or a source dataset found through a
printf-style name can be smaller than its block of the mapping. Reads and
writes of source datasets through a virtual dataset did not check this, so I/O
touching those elements failed with misleading errors such as "can't insert
duplicate key", silently read or wrote the wrong elements, or hung, depending
on the source dataset's layout and chunk size.

The library now checks the elements accessed in each source dataset against the
source dataset's current extent, and fails the read or write with an error
naming the source dataset. I/O on the parts of a virtual dataset that map to
elements inside the source dataset's extent is unchanged.

For printf-style mappings, reading a virtual dataset whose source datasets are
smaller than their blocks previously succeeded and returned undefined values for
the missing elements. It now fails, so applications that relied on the old
behavior must limit the selection to elements that exist in the source datasets.

Reads and writes also now fail, instead of crashing, when a mapping's source
selection has a different rank than its source dataset, such as a 2-D selection
on a scalar or 3-D source dataset.

Fixes GitHub issue #6893.

### Fixed thread-enabled builds on platforms without pthread cancellation support

   CMake now checks whether the pthread cancellation APIs can be compiled and
   linked. On platforms without these APIs, such as Android, the library uses
   its existing no-op cancellation path while retaining thread synchronization
   and thread-safe support. The existing cancellation behavior is unchanged
   on platforms where the check succeeds.

   The thread cancellation test is only enabled when the required pthread
   cancellation APIs are available.

   Addresses GitHub issue #4987.

### Fixed an uninitialized pointer read in H5Pget_fapl_ros3_token()

`H5Pget_fapl_ros3_token()` declared its source pointer without an initializer
and assigned it only when the file access property list actually carried a
session token property. When no token had been set with
`H5Pset_fapl_ros3_token()`, the function still dereferenced that pointer,
reading uninitialized stack memory.

The function now matches `H5Pget_fapl_ros3_endpoint()`: when no token is set,
the destination buffer is zeroed and the call succeeds. Both getters also handle
a NULL stored value, which previously left the caller's buffer untouched in
`H5Pget_fapl_ros3_endpoint()`. The existing behavior of silently truncating a
token value that does not fit the caller's buffer is unchanged, but is now
documented.

Fixes GitHub issue #6757.

### Fixed a heap buffer overflow when reading a corrupted version 2 B-tree node

   The record count for a version 2 B-tree node is read from the file and was not checked against the node's capacity. A corrupted file could declare more records than a node can hold, causing reads past the end of the node image. The library now rejects such a node when it is loaded.

### Fixed a heap buffer overflow when opening a virtual dataset with a corrupted mapping count

   The number of source mappings in a virtual dataset's layout is read from the file and was used to size the mapping list without being checked. A corrupted file could declare a count large enough to overflow the allocation size, so a small buffer was allocated while the library still read and wrote the full number of entries, writing past the end of the buffer when the dataset was opened. The library now rejects a mapping count that would overflow the allocation or that is larger than the global heap block holding the mappings. `H5Pdecode()` likewise rejects an encoded dataset creation property list whose virtual mapping count would overflow, and no longer leaks the partially decoded mappings when decoding fails.

### Fixed conversion of small negative floating-point values to signed integers

   The software floating-point to integer conversion, used for example for big-endian
   data on a little-endian machine, converted negative values with a magnitude below 0.5,
   such as -0.25, to the minimum value of a signed integer type instead of 0 and reported
   `H5T_CONV_EXCEPT_RANGE_LOW` to a conversion exception callback. These values now
   convert to 0, as they do in the hardware conversion path, and no longer raise a range
   exception.

   Fixes GitHub issue #6725

## Java Library

### Fixed crashes in binary output from `H5export_dataset()` and `H5export_attribute()`

   Exporting as binary crashed when a dataset, attribute, array or sequence held more than
   one variable-length string, because the string's length replaced the element size used
   to step to the next element. Where it did not crash, it could write the wrong strings. It
   also crashed on a NULL variable-length string. These strings are now exported correctly,
   and a NULL string is written as nothing, the same as an empty string.

### Fixed empty text output from `H5export_dataset()` and `H5export_attribute()` on macOS

   On macOS, exporting a dataset or attribute as text always wrote a single empty line,
   with no error. The text formatting code branched on an uninitialized format string for
   64-bit integers, which is undefined behavior and broke formatting for every type. That
   format string was replaced with direct format specifiers.

## Configuration

### Fixed an issue with library-private compile definitions being propagated to consuming projects

   For consuming projects linking against a CMake target named hdf5::hdf5 (from CMake's
   FindHDF5 module), the version of this target added to the installed hdf5-config.cmake
   configuration file in 2.3.0 included library-private compile definitions of:

    - `-D_POSIX_C_SOURCE=200809L`
    - `-D_GNU_SOURCE`
    - `-D_LARGEFILE_SOURCE`

   in the `INTERFACE_COMPILE_DEFINITIONS` on Linux systems. This caused those consuming
   projects to inherit these flags at build time, potentially causing breakage. These flags
   were also previously exposed on the existing (hdf5::)hdf5-shared and (hdf5::)hdf5-static
   targets. They are now properly library-private and no longer transitive compile definitions.

### Fixed a crash in the R-tree code on iOS, tvOS, watchOS and visionOS

   `H5_HAVE_DARWIN` was defined only when `CMAKE_SYSTEM_NAME` is `Darwin`, so builds for
   iOS, tvOS, watchOS and visionOS called Apple's BSD-style `qsort_r()` with the GNU
   argument order. The comparator and context pointers were swapped, and the R-tree code
   used for virtual datasets crashed on its first comparison. These builds also skipped
   Darwin's `INT_MAX` limit on the size of a single POSIX read or write.

   `H5_HAVE_DARWIN` is now defined for these platforms too.

   Fixes GitHub issue #6917

### Fixed shared library test failures on Cygwin

   Cygwin builds PE DLLs, but the public API was not declared with
   `__declspec(dllimport)`, so the address of a library function taken by an
   application, such as `H5Eprint1`, did not compare equal to the address the
   library itself uses. The API is now decorated the same way as with MSVC, which
   fixes the `cache_api` and `err_compat` tests. Test helper programs started by
   `runExecute.cmake` now also find the HDF5 DLLs through `PATH`, which fixes the
   `accum` test.

   Addresses GitHub issue #5067

## Tools

### Fixed a heap buffer over-read in h5diff when comparing fixed-length strings

   h5diff computed the length of fixed-length, null-terminated strings with `strlen()` and only
   then clamped it to the string size. A string that fills its whole buffer has no terminator
   inside it, so `strlen()` read past the end of the buffer. This could crash h5diff and the
   h5repack tests, as seen on OpenBSD with the stdio, split and family drivers. The length is now
   computed with `strnlen()` bounded by the string size, which gives the same result without the
   over-read.

## Performance

## Fortran API

## High-Level Library

## Fortran High-Level APIs

## Documentation

## F90 APIs

## C++ APIs

## Testing

# ✨ Support for new platforms and languages

# ☑️ Platforms Tested

A table of platforms tested can be seen on the [wiki](https://github.com/HDFGroup/hdf5/wiki/Platforms-Tested).
Current test results are available [here](https://my.cdash.org/index.php?project=HDF5).

# ⛔ Known Problems

- When performing implicit datatype conversion on specific non-IEEE floating-point format data, HDF5 may improperly convert some data values:

   When performing I/O operations using a non-IEEE floating-point format datatype, HDF5 may improperly convert some data values due to incomplete handling of non-IEEE types. Such types include the following pre-defined datatypes:

    H5T_FLOAT_F8E4M3
    H5T_FLOAT_F8E5M2
    H5T_FLOAT_F6E2M3
    H5T_FLOAT_F6E3M2
    H5T_FLOAT_F4E2M1

   If possible, an application should perform I/O with these datatypes using an in-memory type that matches the specific floating-point format and perform explicit data conversion outside of HDF5, if necessary. Otherwise, read/written values should be verified to be correct.

- When the library detects and builds in support for the _Float16 datatype, an issue has been observed on at least one MacOS 14 system where the library fails to initialize due to not being able to detect the byte order of the _Float16 type [#4310](https://github.com/HDFGroup/hdf5/issues/4310):

     #5: H5Tinit_float.c line 308 in H5T__fix_order(): failed to detect byte order
     major: Datatype
     minor: Unable to initialize object

   If this issue is encountered, support for the _Float16 type can be disabled with a configuration option:

     `CMake: HDF5_ENABLE_NONSTANDARD_FEATURE_FLOAT16=OFF`

- When HDF5 is compiled with NVHPC versions 23.5 - 23.9 (additional versions may also be applicable) and with -O2 (or higher) and -DNDEBUG, test failures occur in the following tests:

   - H5PLUGIN-filter_plugin
   - H5TEST-flush2
   - H5TEST-testhdf5-base
   - MPI_TEST_t_filters_parallel

  Sporadic failures (even with lower -O levels):

   - Java JUnit-TestH5Pfapl
   - Java JUnit-TestH5D

  Also, NVHPC will fail to compile the test/tselect.c test file with a compiler error of `use of undefined value` when the optimization level is -O2 or higher.

   This is confirmed to be a [bug in the nvc compiler](https://forums.developer.nvidia.com/t/hdf5-no-longer-compiles-with-nv-23-9/269045) that has been fixed as of 23.11. If you are using an affected version of the NVidia compiler, the work-around is to set the optimization level to -O1.

- CMake files do not behave correctly with paths containing spaces

   Do not use spaces in paths because the required escaping for handling spaces results in very complex and fragile build files.

- At present, metadata cache images may not be generated by parallel applications. Parallel applications can read files with metadata cache images, but since this is a collective operation, a deadlock is possible if one or more processes do not participate.

- The subsetting option in `ph5diff` currently will fail and should be avoided

   The subsetting option works correctly in serial `h5diff`.

- Flang Fortran compilation will fail (last check version 17) due to not yet implemented: (1) derived type argument passed by value (H5VLff.F90), and (2) support for REAL with KIND = 2 in intrinsic SPACING used in testing.

- Fortran tests HDF5_1_8.F90 and HDF5_F03.F90 will fail with Cray compilers greater than version 16.0 due to a compiler bug. The latest version verified as failing was version 17.0.

- Several tests currently fail on certain platforms:
   MPI_TEST-t_bigio fails with spectrum-mpi on ppc64le platforms.

   MPI_TEST-t_subfiling_vfd and MPI_TEST_EXAMPLES-ph5_subfiling fail with
   cray-mpich on theta and with XL compilers on ppc64le platforms.

- File space may not be released when overwriting or deleting certain nested variable length or reference types.

Known problems in previous releases can be found in the HISTORY*.txt files in the HDF5 source. Please report any new problems found to <a href="mailto:help@hdfgroup.org">help@hdfgroup.org</a>.

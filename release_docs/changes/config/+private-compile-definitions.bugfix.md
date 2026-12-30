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

### Fixed validation and bounds-checking issues in v2 B-trees

   Opening malformed files crashed due to issues such as divide-by-zero, out-of-bounds
   read, and heap-buffer-overflow related to v2 B-trees.
   This group of issues was fixed by validating v2 B-tree header creation parameters
   at runtime instead of with assertions, bounding decoded record counts and checksum
   spans against node capacities and image lengths, and fixing a double-free on
   initialization failure in H5B2__hdr_init().

   Addresses 16 advisories

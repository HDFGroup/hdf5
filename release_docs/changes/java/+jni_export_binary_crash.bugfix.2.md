### Fixed empty text output from `H5export_dataset()` and `H5export_attribute()` on macOS

   On macOS, exporting a dataset or attribute as text always wrote a single empty line,
   with no error. The text formatting code branched on an uninitialized format string for
   64-bit integers, which is undefined behavior and broke formatting for every type. That
   format string was replaced with direct format specifiers.

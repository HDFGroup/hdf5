### Fixed a heap buffer overflow when reading a corrupted version 2 B-tree node

   The record count for a version 2 B-tree node is read from the file and was not checked against the node's capacity. A corrupted file could declare more records than a node can hold, causing reads past the end of the node image. The library now rejects such a node when it is loaded.

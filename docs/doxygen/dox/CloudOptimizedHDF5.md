# Cloud Optimized HDF5 Files {#cloud_optimized_hdf5}

Navigate back: \ref index "Main" / \ref Cookbook
<hr>

[TOC]

# Introduction {#sec_cohdf5_intro}

As more HDF5 files are finding their way into cloud object storage, they are
increasingly being read in place over the network instead of downloaded first. A
file that reads quickly from a local disk can nevertheless be very slow to read
this way. The reason is how the bytes are arranged inside the file, which
impacts the number of separate network requests a reader must make before it
finds what it is looking for.

A cloud optimized HDF5 file is an ordinary HDF5 file whose internal arrangement keeps that number of
requests small. It is not a new file format and it needs no special software to read. It is a file
written, or rewritten, with storage features that the library has offered for a long time, chosen
with object storage in mind.

This page explains why object storage poses different data access requirements, what makes an HDF5
file cloud optimized, which storage features produce such a file, and which settings a reading
application should use with each of them. There is more than one way to do it. Each way has its
strengths and its costs, and the right choice depends on the files and programs that
read them, and on where those readers are. The purpose of this page is to describe all of the
options clearly enough that you can choose among them with confidence.

The page can be read from the top by someone new to the subject, or consulted one section at a
time:

- \ref sec_cohdf5_quick gives the recommendations in brief, for readers who want a starting
  point before the explanation.
- \ref sec_cohdf5_why describes how reading from object storage differs from reading from a file
  system.
- \ref sec_cohdf5_layout shows where the bytes of an HDF5 file are, and why the default arrangement
  is expensive to read from object storage.
- \ref sec_cohdf5_definition states what a cloud optimized file is.
- \ref sec_cohdf5_caches introduces the two caches a reading application can use.
- \ref sec_cohdf5_methods describes each storage feature, with its advantages and its costs.
- \ref sec_cohdf5_readers gives the settings for reading applications.
- \ref sec_cohdf5_choosing compares the approaches and helps you select one.
- \ref sec_cohdf5_recipe shows how to convert existing files with the command-line tools, and how to
  check the result.

The examples use the read-only S3 (ROS3) virtual file driver, the part of the
HDF5 library that reads files directly from Amazon's Simple Storage Service (S3)
and from object stores compatible with it (see \ref ros3_vfd). It is the only
object store driver the HDF5 library currently has. Software built on the
library, such as h5py or netCDF-C, uses this driver only when it is asked to,
and may otherwise read from object storage through an HTTP layer of its own. The
properties that make a file cloud optimized help in that case as well, although
the reader settings named here belong to the HDF5 library and the ROS3 driver.
Sizes are given in binary units: 1 KiB is 1,024 bytes and 1 MiB is 1,048,576
bytes.

# Quick guide {#sec_cohdf5_quick}

This section gives the recommendations of this page, for readers who
need a starting point right away. Each item links to the section that explains it.

![Figure 1. A starting point for choosing the layout of a cloud optimized file](cohdf5_quick_guide.svg)

The outcomes in Figure 1 are starting points and not rules. The figure leaves
out some situations, such as readers who pay for the bytes they transfer, and
files that are written and read by the same organization.
\ref subsec_cohdf5_choosing_guide covers them and gives the reasons for each
outcome.

## If you produce files {#subsec_cohdf5_quick_write}

Existing files are converted with `%h5repack`, which writes a new file and leaves the original
untouched. The option `--low=2` in the commands below selects the newer chunk indexes (see
\ref subsec_cohdf5_less). Leave it out when HDF5 1.8 must be able to read the files.

The size of a consolidated metadata block comes from the amount of internal metadata in the file,
which the second command reports on its `File metadata` line:

```
h5repack --low=2 original.h5 pass1.h5
h5stat -S pass1.h5
h5repack --low=2 -M 6291456 original.h5 consolidated.h5
```

The metadata block size is that amount rounded up to the next whole mebibyte. In this example the
file holds 5.3 MiB of metadata, so the metadata block is 6 MiB, or 6,291,456 bytes.

For paged aggregation one command is enough, provided that no stored chunk is larger than half a
page, which is 4 MiB with the pages of 8 MiB used here:

```
h5repack --low=2 -S PAGE -G 8388608 original.h5 paged.h5
```

Each step of both conversions, and how to check the result, is explained in
\ref sec_cohdf5_recipe. An application that writes the files itself sets the same properties when
it creates them, as shown for the
\ref subsubsec_cohdf5_consolidated_apply "consolidated metadata block" and for
\ref subsubsec_cohdf5_paged_apply "paged aggregation".

Two more recommendations apply with every layout:

- Use fixed-length datatypes in place of variable-length strings and sequences, in attributes and
  in datasets. The datatype is chosen when an attribute or a dataset is created, so this is a
  matter for the application that writes the files (see \ref subsubsec_cohdf5_vlen_fixed).
- Keep the chunks between 1 and 4 MiB before compression, and compress them well. `%h5repack` can
  give the datasets of an existing file new chunk shapes and filters (see
  \ref subsec_cohdf5_chunks).

## If you read files {#subsec_cohdf5_quick_read}

Use HDF5 2.2.0 or later with the ROS3 driver (see \ref ros3_vfd). Its block cache is switched on by
default. It fetches a file in large pieces of one size, called cache blocks, and for a file written
with default settings that alone turns thousands of requests into tens or hundreds. The settings
that improve on the defaults depend on the layout of the file:

- For a file written with default settings, use cache blocks of 24 MiB or more.
- For a file with a consolidated metadata block, use cache blocks of 8 MiB to read parts of
  datasets, and of 24 MiB or more to read whole datasets.
- For a file with paged aggregation and pages of 8 MiB, there is nothing to set. The ROS3 driver
  sets up a page buffer of 64 MiB by itself. For other page sizes, set a page buffer of at least
  eight pages.

Whenever you change the size of the cache blocks, keep the cache itself at least eight times as
large as one of them. A file of up to a few hundred mebibytes can also be fetched whole with one
request and opened from memory. Versions of the library earlier than 2.2.0 have no block cache, but
they can still read a paged file efficiently through the page buffer. From HDF5 2.0.0 the ROS3
driver switches it on by itself, and with earlier versions the application has to.
\ref sec_cohdf5_readers covers all of these.

# Why object storage is different {#sec_cohdf5_why}

## Reading from a file system {#subsec_cohdf5_why_fs}

When a program reads a file from a local disk, the operating system does a great deal of quiet
work on its behalf. It keeps recently used parts of the file in memory. It notices when a program
reads sequentially and fetches the next part before it is asked for. It answers a request for a
few hundred bytes in microseconds. Network and parallel file systems, such as NFS or Lustre, take
longer for each operation, but they offer the same model: a file is opened once, and from then on
any range of its bytes can be read cheaply, with caching and read-ahead standing between the
application and the storage device.

The HDF5 library was designed for this model. It reads exactly the bytes it needs at the moment it
needs them, which in practice means a large number of very small reads. On a file system this is
the efficient thing to do, because small reads are cheap and reading more than necessary would
only waste memory.

## Reading from object storage {#subsec_cohdf5_why_object}

Object storage works differently. There is no file to open and no file system underneath. An
object is retrieved with an HTTP GET request, and to read only part of an object a reader sends a
request that names a range of bytes. Every such request stands alone. It is authenticated, routed
and answered separately from all the others, and it takes a noticeable and nearly constant time
before the first byte of the answer arrives whether the request asks for a hundred bytes or
several mebibytes. From a computer in the same cloud region as the storage, that time is typically
a few tens of milliseconds. From anywhere else it is longer.

Nothing stands between the application and the object store to soften this cost. There is no
operating system cache and no read-ahead, unless the reading software provides them itself.

![Figure 2. Reading part of a file from a file system and from object storage](cohdf5_storage_models.svg)

| | Local or network file system | Object storage |
|---|---|---|
| How bytes are reached | A file is opened once, then read by offset and length | Each read is a separate HTTP request for a range of bytes in an object |
| Cost of one small read | Microseconds | Tens of milliseconds or more, almost independent of the size of the read |
| Caching and read-ahead | Provided by the operating system and the file system | Only what the reading software provides |
| What is charged for | Usually nothing for each read | Usually each request, and each byte transferred out of the storage region |

## What a read costs {#subsec_cohdf5_why_cost}

The time needed to read something from object storage is described well by a simple sum:

```
time  =  number of requests x time for one request
       + bytes transferred / bandwidth
```

Two consequences of this sum shape everything that follows.

The first is that the number of requests matters far more than the number of bytes whenever the
reads are small. Ten thousand reads of 500 bytes each return less than five mebibytes, an amount
that a good connection transfers in a fraction of a second. If each request takes 25 milliseconds,
however, those ten thousand requests take more than four minutes. The data is small and the waiting
is long.

The second is that it can be worth transferring bytes that are not needed in order to avoid a
request. The break-even amount is the time for one request multiplied by the bandwidth. Inside a
cloud region, where bandwidth is high, it pays to download a few mebibytes of unwanted data if
doing so saves a single request. On a home or office connection to a distant region, where every
mebibyte takes much longer to arrive, the break-even amount falls to a few hundred kibibytes. For
a reader who pays for each byte that leaves the cloud region, unwanted bytes cost money as well as
time. This is the reason no single configuration is best for every reader, and why several of the
choices described below depend on who the readers are.

One property of the HDF5 library makes the number of requests even more important. The library
sends one request at a time and waits for the response before it sends the next. The total time is
therefore the sum over all requests, and reducing their number is the most effective thing a file
layout can do.

# How an HDF5 file is laid out {#sec_cohdf5_layout}

## Internal file metadata and raw data {#subsec_cohdf5_layout_kinds}

The bytes of an HDF5 file are of two kinds.

*Raw data* is the content of the datasets: the numbers, strings and other values that the file
exists to hold. In most files it accounts for nearly all of the bytes.

*Internal file metadata* is everything the library needs in order to find and interpret the raw
data. It includes the superblock at the start of the file, an object header for every group and
dataset, the structures that record which objects belong to which group, and the chunk indexes
that record where each chunk of a chunked dataset is stored. An object header describes one
object. For a dataset it holds the shape, the datatype, the storage layout, the filters, and the
attributes attached to the dataset.

Throughout this page the word metadata means this internal bookkeeping. It is
related to, but not the same as, metadata in the everyday user sense of
descriptive information about data. The attributes that users attach to groups
and datasets are stored inside the internal file metadata, with one important
exception that is described in \ref subsec_cohdf5_vlen.

## Why the metadata ends up scattered {#subsec_cohdf5_layout_scattered}

By default the library allocates space in a file as objects are created and data is written, in the
order in which those things happen. Space for internal metadata is set aside in small pieces of
2,048 bytes, called metadata blocks. When a metadata block is full, the next one is placed at the
current end of the file, after whatever raw data has been written in the meantime.

A program that creates a dataset, writes its values, creates the next dataset, writes its values,
and so on, therefore produces a file in which small pieces of metadata alternate with long stretches
of raw data from the first byte to the last. Most HDF5 files in existence look like this. This page
calls it the default layout.

![Figure 3. Internal file metadata scattered through a file written with default settings](cohdf5_scattered_metadata.svg)

## What scattered metadata costs {#subsec_cohdf5_layout_cost}

Consider what it takes to open a file and reach a single dataset. The library
reads from the following internal objects: the superblock, the object header of
the root group, the structures that list the members of that group, the object
header of the next group on the path, and so on until it reaches the object
header of the dataset, and finally the chunk index that says where the data is.
Every one of these is a separate small read. The first read of an object header,
for example, asks for 512 bytes, and one node of the default chunk index is two
to three kibibytes.

On a file system these reads go unnoticed. Over object storage, when nothing
caches them, each one is a request. A program that lists or inspects everything
in a file issues thousands or tens of thousands of requests to collect a few
mebibytes of metadata. In tests with files between a few hundred mebibytes and
about two gibibytes, read with no caching at all, walking through the metadata
took the great majority of the total time. Transferring the data itself was the
smaller part.

The first goal of cloud optimization follows directly from this. The internal
file metadata must be arranged so that a reader can collect it with a small
number of requests, preferably with just one.

# What makes an HDF5 file cloud optimized {#sec_cohdf5_definition}

A cloud optimized HDF5 file is a valid, ordinary HDF5 file whose layout allows a reader to obtain
what it needs from object storage with a small number of requests, each of which returns mostly
useful bytes. Such a file has the following characteristics.

1. Its internal file metadata is stored together. A reader can fetch all of it with one request, or
   with a few requests for neighboring parts of the file, instead of thousands of requests spread
   over the whole file.
2. It contains little or no variable-length data. The values of its attributes are stored with
   the rest of the metadata, and the values of its datasets are stored in the chunks, so that a
   reader does not have to collect them piece by piece from elsewhere in the file.
3. Its dataset chunks have a shape, a size and an arrangement in the file that suit the way the
   data will be read, and they are compressed well, so that one request brings a useful amount of
   data.

None of these characteristics changes the file format. A cloud optimized file can be opened by any
application that reads HDF5 files, including ones that know nothing about object storage, and it
remains a perfectly good file on a local disk. The exceptions are the few features that require a
minimum version of the library, which are pointed out where they are described.

# How the library caches what it reads {#sec_cohdf5_caches}

The library offers two caches that trade many small reads for fewer and larger
requests. Each one works with a different kind of file. The ROS3 block cache
works with every file except those created with paged aggregation, a storage
feature that divides a file into pages of one fixed size and is described in
\ref subsec_cohdf5_paged. The page buffer works only with those.

| | ROS3 block cache | Page buffer |
|---|---|---|
| What it keeps in memory | Cache blocks, which are pieces of one fixed size cut from the file at regular offsets, whatever they contain | Whole file space pages |
| Files it works with | Files that do not use paged aggregation, which is nearly all existing files | Only files created with paged aggregation |
| Who chooses the size of the unit | The reader. The default cache block is 16 MiB | The writer, once, when the file is created |
| Memory it uses by default | 128 MiB, which holds eight cache blocks of 16 MiB | None in general. With the ROS3 driver since HDF5 2.0.0, 64 MiB unless the application sets another size |
| Function that configures it | H5Pset_fapl_ros3_block_caching() | H5Pset_page_buffer_size() |
| Available since | HDF5 2.2.0 | HDF5 1.10.1 |

The two caches are alternatives and do not work as layers. When a file was created with paged
aggregation, the ROS3 driver switches its block cache off and leaves the caching to the page
buffer.

The library also has a metadata cache, which does a different job (see \ref TNMDC). It keeps
metadata in memory once it has been read and decoded, so a piece of metadata is normally fetched
from storage only once while a file is open. It does nothing to reduce the requests needed to read
that metadata the first time, which is what the two caches above are for.

The block cache is switched on by default and it changes what happens when a
file with the default layout is read. With the block cache, the first small read
that falls inside a cache block causes the whole block to be fetched, and later
reads that fall inside the same block are answered from memory.

![Figure 4. A file with the default layout read through the ROS3 block cache](cohdf5_block_cache.svg)

For a file with scattered metadata this is a great improvement. Thousands of requests become tens or
hundreds, with no change to the file. It has a price, which Figure 4 shows: gathering metadata that
is spread over the whole file means fetching most of the cache blocks in the file, including a great
deal of raw data that nobody asked for. When the cache is large enough to hold the entire file, each
block is fetched once and the bytes transferred equal the size of the file. When the cache is
smaller than that, blocks are discarded to make room and may have to be fetched again, and the total
transferred can exceed the size of the file.

Reading a file with the default layout through a generously sized block cache is therefore the
simplest approach of all, and for small files it is hard to improve on. The storage features
described next reduce the requests and the bytes further, and they matter most for files that are
larger than the memory a reader can afford.

# Storage features for cloud optimization {#sec_cohdf5_methods}

Six storage features contribute to a cloud optimized file. The first two are alternative ways to
keep the internal metadata together, and a file uses one or the other. The third is a specialized
feature with significant restrictions, which can be used alone or added to either of the first two.
The last three can be combined freely with any of the others.

| Feature | What it does | How it is applied | Reader cache it pairs with |
|---|---|---|---|
| \ref subsec_cohdf5_consolidated | Gathers all internal metadata into one metadata block at the start of the file | H5Pset_meta_block_size(), or the `-M` option of `%h5repack` | ROS3 block cache |
| \ref subsec_cohdf5_paged | Divides the file into pages of one size, with metadata and raw data in separate pages | H5Pset_file_space_strategy() and H5Pset_file_space_page_size(), or the `-S PAGE` and `-G` options of `%h5repack` | Page buffer |
| \ref subsec_cohdf5_image | Stores a copy of the metadata that the library loads with a single read | H5Pset_mdc_image_config() | Loaded automatically by libraries that support it |
| \ref subsec_cohdf5_less | Reduces the amount of internal metadata | H5Pset_libver_bounds(), or the `--low` option of `%h5repack` | Any |
| \ref subsec_cohdf5_vlen | Keeps attribute values inside the internal metadata and dataset values inside the chunks | Choice of datatype when an attribute or a dataset is created | Any |
| \ref subsec_cohdf5_chunks | Makes each request for data bring a useful amount of it | H5Pset_chunk() and compression filters, the order of writing, or `%h5repack` | Any |

The C examples in this section leave out error checking to stay short. Each `%h5repack` command
shows only the options of the feature it illustrates, and \ref sec_cohdf5_recipe puts them together.

## Consolidated metadata block {#subsec_cohdf5_consolidated}

### How it works {#subsubsec_cohdf5_consolidated_how}

The size of the metadata blocks, in which the library sets aside space for internal metadata, is a
property the writer controls. When that size is set to a value larger than all of the internal
metadata the file will ever contain, the library reserves a single metadata block at the start of
the file and places every piece of metadata inside it. The raw data follows. The scattering shown in
Figure 3 does not occur, because the first metadata block never fills up and a second one is never
needed.

![Figure 5. The default layout, and the same file with its metadata consolidated into one metadata block](cohdf5_consolidated_metadata.svg)

A reader that uses the block cache then collects all of the metadata with one or two requests for
neighboring cache blocks at the start of the file. Reading all of the metadata in a file, which
takes thousands of requests with the default layout, stops being a noticeable cost.

### How to apply it {#subsubsec_cohdf5_consolidated_apply}

In an application that writes a file, set the metadata block size on the file access property
list that is used to create the file:

```c
hid_t fapl = H5Pcreate(H5P_FILE_ACCESS);

/* A metadata block of 6 MiB, for a file that holds less than 6 MiB of internal metadata */
H5Pset_meta_block_size(fapl, 6 * 1024 * 1024);

hid_t file = H5Fcreate("consolidated.h5", H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
```

An existing file is converted with `%h5repack`, which copies the file and applies the new metadata
block size to the copy:

```
h5repack -M 6291456 original.h5 consolidated.h5
```

### How to choose the metadata block size {#subsubsec_cohdf5_consolidated_size}

The metadata block must be at least as large as all of the internal metadata in the file. Two facts
decide how much larger it should be.

If the metadata block is too small, the metadata is divided among several
blocks. Their number is the total amount of metadata divided by the block size,
rounded up, and every block after the first is placed wherever the end of the
file happened to be when the previous one filled up. Only a block that holds
everything produces the single piece at the start of the file.

If the metadata block is too large, the part of it that is not used remains in the file as empty
space. The library does not reclaim it. A block that is a mebibyte larger than necessary makes the
file a mebibyte larger.

The practical rule is to find out how much metadata the file contains and to round that amount up
modestly, for example to the next whole mebibyte, instead of choosing a very large value for
safety.

For an existing file, the `h5stat` tool reports the amount on its `File metadata` line. Measure a
copy that `%h5repack` has made with the options the final file will have, because options such as
`--low=2` change the amount of metadata.
\ref subsec_cohdf5_recipe_consolidated "The conversion recipe" gives the steps.

```
h5stat -S pass1.h5
```

For a file that an application is about to write, measure a representative file that the same
application has produced. When no such file exists yet, write the first one without a consolidated
metadata block and measure it. That file can be consolidated afterward with `%h5repack`.

Choices that change the amount of metadata, in particular the library version bounds described in
\ref subsec_cohdf5_less, must be made before the metadata block size is chosen. A metadata block
sized for the larger, default amount of metadata leaves the difference in the file as empty space.

### Reading a file with a consolidated metadata block {#subsubsec_cohdf5_consolidated_read}

A file with a consolidated metadata block is read with the ROS3 block cache, which is on by default.
The metadata needs only one or two neighboring cache blocks whatever their size, so the cache block
size can be chosen for the raw data alone. Cache blocks of 8 MiB suit an application that reads
parts of datasets, because each request then brings little data that was not asked for. Larger
cache blocks suit an application that reads whole datasets. A file with the default layout does not
leave this choice, because it needs large cache blocks to pick up its scattered metadata.
\ref subsec_cohdf5_readers_table lists the settings, and \ref subsec_ros3_block_cache explains
the choice.

The two kinds of block are easy to confuse. The metadata block is part of the file, and the writer
chooses its size once, to fit the metadata. A cache block is the unit in which a reader fetches the
file, and each reader chooses its size when it opens the file. The two sizes do not have to match.

### Strengths {#subsubsec_cohdf5_consolidated_pro}

- Opening the file and reading all of its metadata usually takes one request, and two at most.
- The file format does not change. Every version of the library and every HDF5 application reads
  the file as before.
- The reader keeps the freedom to choose how much to fetch with each request. The same file serves a
  program running inside the cloud region and a person working on a laptop elsewhere, each with the
  cache block size that suits its connection.
- Far fewer bytes are transferred than when a file with the default layout is read through the block
  cache, because the reader no longer fetches cache blocks from all over the file to find the
  metadata.
- The ROS3 block cache stays in use for the raw data.

### Costs and limits {#subsubsec_cohdf5_consolidated_con}

- The amount of metadata must be known, or estimated, before the file is written. Converting an
  existing file takes a measurement first and then the conversion.
- The unused part of the metadata block stays in the file.
- The metadata block size is a file access property. It applies to the session that sets it and is
  not recorded in the file. An application that later reopens the file to add objects must set it
  again, and metadata added after the metadata block is full is placed elsewhere in the file.
- The advantage depends on a reader that fetches whole cache blocks. An application that reads the
  file with no block cache still issues one request for each small metadata read, however neatly the
  metadata is arranged. Versions of the library earlier than 2.2.0 do not have the block cache.
- Variable-length data is not gathered into the metadata block. The values of variable-length
  attributes, in particular, are stored elsewhere in the file, for the reason explained in
  \ref subsec_cohdf5_vlen.
- The advantage shrinks as the reader's cache approaches the size of the file. When the cache can
  hold the whole file, every cache block is fetched once regardless of the layout.

## Paged aggregation {#subsec_cohdf5_paged}

### How it works {#subsubsec_cohdf5_paged_how}

Paged aggregation is one of the strategies the library can use to allocate space in a file. It is
chosen when the file is created. The file is divided into pages of one fixed size. Internal metadata
and raw data are placed in separate pages, small items are packed together inside a page, and
nothing smaller than a page is allowed to cross a page boundary. Anything as large as a page or
larger is stored outside of any page, in its own range of bytes.

A reading application uses the library's page buffer with such a file. The page buffer fetches one whole
page for each request and keeps a number of pages in memory. A small read of metadata therefore
brings in a page full of other metadata, and a read of one chunk brings all the chunks stored in the same page.

![Figure 6. A file created with paged aggregation, read through the page buffer](cohdf5_paged_file.svg)

### How to apply it {#subsubsec_cohdf5_paged_apply}

The strategy and the page size are file creation properties, available since HDF5 1.10.1:

```c
hid_t fcpl = H5Pcreate(H5P_FILE_CREATE);

H5Pset_file_space_strategy(fcpl, H5F_FSPACE_STRATEGY_PAGE, false, 1);
H5Pset_file_space_page_size(fcpl, 8 * 1024 * 1024);   /* pages of 8 MiB */

hid_t file = H5Fcreate("paged.h5", H5F_ACC_TRUNC, fcpl, H5P_DEFAULT);
```

An existing file is converted with `%h5repack`:

```
h5repack -S PAGE -G 8388608 original.h5 paged.h5
```

Both the strategy and the page size must be given. The two are separate properties, and a page
size that is set without the paged strategy has no effect on how space in the file is allocated.

### How to choose the page size {#subsubsec_cohdf5_paged_size}

The page size is the most consequential decision in this approach. It is recorded in the file, and
a reader cannot change it.

Choose mebibytes, not kibibytes. The default page size is 4,096 bytes, a value that matches the
pages of operating systems and local disks. Over object storage each request brings one page, so
with the default size every request returns four kibibytes and the reader is no better off than
with scattered metadata.

\attention Selecting the paged strategy while leaving the page size at its default is the one
configuration to avoid. The file is paged, so the ROS3 block cache is switched off, and the pages
are too small for the page buffer to help.

Make the page larger than anything that should be cached. A read that is as large as a page, or
larger, goes around the page buffer and directly to storage. The page should therefore be larger
than every metadata structure in the file and at least twice as large as the largest stored chunk.
Twice, because a chunk larger than half a page cannot share its page with another chunk of the same
size. Each of them then takes a request of its own, as it would with no page buffer, and leaves
much of its page empty. When chunks are not compressed and all have one size, a page size that is
a whole multiple of the chunk size wastes no space. Otherwise the space left over at the end of
each page stays empty.

A page of 8 MiB is a well-supported choice. The ROS3 driver sets up a page
buffer of 64 MiB by default, which holds eight pages of that size. The S3 client
that the driver uses also divides larger requests into parts of 8 MiB (see
\ref subsec_ros3_block_cache), so each page arrives as a single transfer. Pages
larger than 8 MiB oblige every reader to enlarge the page buffer, because the
default buffer holds only four pages of 16 MiB and a single page of 64 MiB.

### Reading a paged file {#subsubsec_cohdf5_paged_read}

Since HDF5 2.0.0, the ROS3 driver switches to the page buffer if the file is
paged, with the default size of 64 MiB unless set by the application. With
earlier versions the application must set the page buffer size itself, or the
file is read with almost no caching. Applications that set the size themselves
should make it at least eight times the page size. Tests so far indicate that
caching eight pages is sufficient. Enlarging the page buffer beyond that changed
neither the time nor the bytes transferred by much.
\ref sec_cohdf5_readers gives the settings.

### Strengths {#subsubsec_cohdf5_paged_pro}

- The strategy and the page size are recorded in the file. Every reader sees the same
  arrangement, and since HDF5 2.0.0 the ROS3 driver switches the page buffer on without any action
  by the application.
- The bytes transferred stay close to what the reader actually uses. A page buffer does not fetch
  more than the size of the file in the way a block cache that is too small for a file with the
  default layout can.
- The memory needed is modest and predictable, at about eight pages.
- The page buffer has been part of the library since HDF5 1.10.1. Applications built with
  versions earlier than 2.2.0, which have no block cache, can still read a paged file efficiently.
  From 2.0.0 the ROS3 driver switches the page buffer on for them, and before that they have to
  switch it on themselves.
- Raw data is organized as well as metadata. Small datasets and neighboring chunks share pages
  and arrive together.

### Costs and limits {#subsubsec_cohdf5_paged_con}

- The page size is permanent. It can be changed only by rewriting the file with `%h5repack`, and
  one size has to serve every reader.
- Space that does not fill a page stays in the file as padding, and the file
  grows. The pages that hold internal metadata are never completely full, so
  metadata takes up more room in a paged file than its own size, typically 20 to
  80 percent more. For raw data the amount depends on how well the chunks fit
  into the pages.
- One request brings exactly one page. The page buffer does not read ahead, so reading a hundred
  pages takes a hundred requests.
- The ROS3 block cache is switched off for every paged file, whether or not a page buffer is in
  use. A paged file opened with the page buffer disabled has almost no caching at all.
- Chunks constrain the page size. A stored chunk as large as a page or larger is never cached, and
  each read of such a chunk is a separate request.
- The page buffer cannot be used with the parallel (MPI) file drivers.

## Metadata cache image {#subsec_cohdf5_image}

While a file is open, the library keeps the internal metadata it has read in its metadata cache.
When asked to, it writes the contents of that cache into the file in one piece when the file is
closed. This piece is a metadata cache image. A library that later opens the file reads the image
with one read and fills its metadata cache from it, without fetching the individual pieces of
metadata. An image can be added to an existing file, whatever its layout.

The feature suits only the case in which one party controls both the writing of the files and the
software that reads them, for these reasons:

- Cache images were introduced in HDF5 1.10.1. A library that does not support them, which includes
  every earlier version, refuses to open a file that contains one, even for reading.
- None of the command-line tools creates an image. An application has to request it with
  H5Pset_mdc_image_config() while it has the file open for writing.
- The image holds whatever was in the metadata cache when the file was closed, so the application
  has to read all of the metadata first, and there is no way to check afterward that the image is
  complete.
- The image is a copy, so the file grows by about the size of its metadata. It also does not
  survive the next time the file is opened for writing, unless that session asks for it again.

## Newer chunk indexes {#subsec_cohdf5_less}

Whatever arrangement is chosen, a file with less internal metadata is cheaper to
read. In a file with chunked datasets, most of the internal metadata usually
belongs to the chunk indexes, so that is where the amount can be reduced the
most.

A chunk index records where every chunk of a dataset is stored. For
compatibility with old versions of the library, a file written with default
settings uses the original kind of index, a version 1 B-tree, for every chunked
dataset. This index is made of nodes of two to three kibibytes, each of which
can describe up to 64 chunks and is allocated in full even when it describes
only one or two. Finding a chunk means walking down the tree, one small read for
each node on the way.

An application can tell the library how old a version of HDF5 must still be able to read a file.
This limit is the lower library version bound, set with H5Pset_libver_bounds(), and by default it
is the earliest version there is. Raising it to HDF5 1.10 allows the library to choose a more
compact index for each dataset, according to its shape: no index at all for a dataset that has a
single chunk, a plain array for a dataset whose dimensions are fixed or that can grow in one
dimension, and a newer kind of B-tree for the rest.

For a typical dataset the newer indexes take a quarter to a sixth of the space. For a file with
many small datasets of only a few chunks each, the saving is much larger, because every such
dataset otherwise pays for a whole B-tree node. The array indexes are also stored as one
contiguous piece that is read at once.

The bound is set on the file access property list before the file is created:

```c
H5Pset_libver_bounds(fapl, H5F_LIBVER_V110, H5F_LIBVER_LATEST);
```

With `%h5repack` the same is done with the `--low` option, where the value 2 stands for HDF5 1.10:

```
h5repack --low=2 original.h5 compact.h5
```

A file written this way cannot be read by HDF5 1.8 or earlier.

## Avoiding variable-length data {#subsec_cohdf5_vlen}

Variable-length datatypes allow every element of a dataset or of an attribute to
have its own length. The two most common kinds are variable-length strings and
variable-length sequences of numbers. They are convenient, and many applications
and conventions use them as a matter of course, variable-length strings above
all. They are also stored in a way unlike anything else in an HDF5 file, and
that makes them the most expensive kind of data to read from object storage.

The advice of this page is to keep variable-length data in a cloud optimized
file to a minimum, and to avoid it completely where that is possible. This
applies to the values of datasets as much as to the values of attributes.

### How variable-length data is stored {#subsubsec_cohdf5_vlen_where}

A value with a fixed-length datatype is stored where one expects to find it. The
value of an attribute is inside the object header of the object it describes,
together with the name, the datatype and the shape of the attribute, so it is
internal file metadata in every respect. The values of a dataset are inside the
chunks of the dataset.

A value with a variable-length datatype is stored somewhere else. The place
where the value would be holds only a reference of 16 bytes, called a heap
identifier. The value itself is in a separate structure, a _global heap
collection_, at another location in the file. This holds for both attributes and
datasets.

For an attribute, the object header holds the heap identifier and a collection
holds the value.

![Figure 7. Where the value of a fixed-length and of a variable-length string attribute is stored](cohdf5_vlen_storage.svg)

For a dataset, the chunks hold nothing but heap identifiers, one for each
element. The values of the elements are in as many collections as it takes to
hold them.

![Figure 8. Where the values of a dataset with a fixed-length and with a variable-length datatype are stored](cohdf5_vlen_dataset.svg)

A collection is small. It is 4,096 bytes to begin with and seldom grows beyond
64 KiB, so a large amount of variable-length data is divided among a large
number of global heap collections.

### Why it matters for cloud access {#subsubsec_cohdf5_vlen_why}

Three properties of this storage make it expensive to read from object storage.

The collections are scattered. The library allocates global heap collections as raw data, not as
internal metadata, so none of the features that keep the metadata together applies to them. A
collection is placed at whatever point in the file the writer has reached when the value is
written. An application that creates a dataset, writes its values and then adds its attributes,
one dataset after another, leaves collections scattered among the raw data over the whole length
of the file.

Every collection is read separately. The library fetches a collection when it needs a value from it.
Reading many values means reading many collections, and unless they happen to lie close together in
the file, each of them takes a request of its own or pulls in a cache block or a page of its own.

The values are not compressed. Filters are applied to chunks, and in a dataset with a
variable-length datatype the chunks contain only heap identifiers. Compression that is set on such
a dataset shrinks the identifiers and leaves the values as they are.

For attributes, the consequence is easy to overlook. A file can have all of its internal metadata
consolidated in one metadata block, and a reader can collect it with a single request, and yet
reading the units, the long names and the other descriptive attributes of its datasets still takes
many additional requests, each of which fetches a cache block from a different part of the file. In
a file with thousands of variable-length attributes, the collections can be spread over most of the
cache blocks in the file, and reading the attribute values then takes many times longer than it
would if they were stored together.

![Figure 9. The values of variable-length attributes remain scattered when the metadata is consolidated](cohdf5_vlen_scatter.svg)

For datasets, the consequences go further.

- Reading a chunk brings none of the values. They arrive only with the collections, which are
  fetched one after another. The guidance on chunk shape and chunk size in
  \ref subsec_cohdf5_chunks has little effect, because a chunk of heap identifiers is small and
  what the reader wants is somewhere else.
- The amount of data involved can be large. The values of a variable-length dataset can
  be a large part of the file.
- Because the values are not compressed, they take more space in the file and more bytes on the
  network than the same values would in an ordinary compressed dataset.

In a file created with paged aggregation, the collections are placed in raw data pages, not in
metadata pages, so reading variable-length values means fetching raw data pages as well.

Global heap collections also hold content that the author of a file never declared as
variable-length. A \ref H5R_UG "region reference", which points to a selection of elements in a
dataset, keeps the description of that selection in a collection. A \ref VDSTN "virtual dataset"
keeps the list that maps it to its source datasets there. And when
\ref H5DS_UG "dimension scales" are attached to a dataset, the attribute that records them,
`DIMENSION_LIST`, holds a variable-length list of references for each dimension. Reading any of
these means fetching collections, at the cost described above.

The last of the three concerns everyone who writes files with the netCDF-C library, because that
library uses dimension scales for the dimensions of every variable. A netCDF-4 file therefore
always contains some variable-length data, whether or not its author defined any. The amount is
small, roughly one short entry for each dimension of each variable. It is part of how netCDF-4
files are built, so it cannot be switched off and there is nothing for the author of a file to do
about it. The recommendations that follow apply to the data whose datatype the author chooses.
For text in a netCDF-4 file, that is the choice between the `NC_STRING` type, which is a
variable-length string, and the `NC_CHAR` type, which is fixed-length.

### What to use instead {#subsubsec_cohdf5_vlen_fixed}

For text, use a fixed-length string datatype, in attributes and in datasets. The values of
attributes then move into the object headers, where they are read together with all other
metadata, and the values of datasets move into the chunks, where they are compressed and where
one request brings many of them.

```c
const char *units = "degrees_north";

hid_t type = H5Tcopy(H5T_C_S1);
H5Tset_size(type, strlen(units) + 1);   /* fixed-length, large enough for the value */

hid_t space = H5Screate(H5S_SCALAR);
hid_t attr  = H5Acreate2(dset, "units", type, space, H5P_DEFAULT, H5P_DEFAULT);
H5Awrite(attr, type, units);
```

Fixed-length strings do not make a file noticeably larger. A short value takes
less room in the object header than the bookkeeping a variable-length value
needs there, and a longer one adds about its own length to the metadata, which
is a small amount for typical descriptive attributes.

In a dataset of strings, the fixed-length datatype has to be as long as the
longest value, and the shorter values are padded. The padding costs little,
because the chunks are compressed and padding compresses very well.

For sequences of numbers whose lengths differ, store all of the values one after
another in one ordinary dataset, and store the length of each sequence in a
second dataset. Both are then chunked, compressed and cached like any other
data. When the lengths differ only a little, a dataset with one more dimension,
long enough for the longest sequence and padded with a fill value, is simpler
still.

When the size of a consolidated metadata block is being chosen, remember that fixed-length attribute
values are counted as metadata and need room in it.

### When variable-length data cannot be avoided {#subsubsec_cohdf5_vlen_keep}

Some variable-length data may have to stay. A convention or a library may prescribe the datatype,
or the values may be so long, or differ so widely in length, that padding them to one size would
cost more than it saves. In that case the aim is to keep such data small in amount and close
together in the file.

- Keep variable-length data out of large datasets, and out of the attributes that readers consult
  most often.
- Write it in one go. Collections are placed where the writer happens to be in the file, so an
  application that writes all of its variable-length values together, instead of interleaving them
  with the writing of other data, tends to end up with the collections next to one another. A single
  request for a cache block or a page then covers many of them.
- Do not count on a tool to repair the layout afterward. No tool gathers global heap collections
  that are already scattered. When `%h5repack` copies a file, it copies the attributes of each
  object right after the data of that object, so the copy has the same scattering as the original,
  whatever metadata block size is given.

A reader whose cache holds the entire file is not affected by the scattering, because the
collections arrive with cache blocks that are fetched in any case. The scattering matters for files
larger than the reader's cache.

## Chunk shape, size and layout {#subsec_cohdf5_chunks}

The features described so far concern the internal metadata. Once a reader has it, what remains is
reading the raw data, and for chunked datasets the chunks decide what that costs. The page
\ref hdf5_chunking explains chunked storage in general. This section covers what is specific to
reading from object storage.

A chunk is the smallest unit of a chunked dataset that can be read from the file. To obtain any
value in a chunk, the library reads the whole stored chunk and, if the dataset is compressed,
decompresses all of it. When nothing caches the reads, each chunk is fetched with a request of its
own.

### Chunk shape and chunk size {#subsubsec_cohdf5_chunks_size}

Two properties of a chunk are easily confused, and it helps to describe them clearly.

The *chunk shape* is the number of dataset elements in a chunk along each dimension, for example
1 by 512 by 1,024. It is what H5Pset_chunk() sets. The shape decides which values are stored
together, and therefore which values arrive together.

The *chunk size* is the number of bytes in a chunk. Before compression it is the number of
elements in the chunk multiplied by the size of one element. A chunk with the shape in the example
holds 524,288 elements, which makes it 2 MiB of 32-bit values or 4 MiB of 64-bit values. After
compression the chunk is as large as the applied filters leave it. This stored size is the number of bytes
that travels over the network.

The two are chosen for different reasons.

The chunk shape should follow the way the data is most often read, so that a typical selection is
covered by a small number of whole chunks and little of each chunk is unwanted.

The chunk size sets the scale of every data request, and it pulls in two directions. Very small chunks
multiply the number of requests, and they enlarge the chunk indexes as well, which adds to the
metadata. Very large chunks make a reader who wants a small part of a dataset transfer and
decompress far more than is needed. For data that is read from object storage, a chunk size
between 1 and 4 MiB before compression is a good range.

In practice the two are settled together. The access pattern suggests the proportions of a chunk,
and the size range decides how large a chunk of those proportions should be.

### Compression {#subsubsec_cohdf5_chunks_compression}

The recommended range refers to the chunk before compression. What a reader transfers is the stored
chunk, and the better the data compresses, the smaller the stored chunk is. Good compression helps
twice when reading from object storage. Each chunk takes fewer bytes to transfer. And because the
stored chunks are smaller, more of them fit into one cache block or one file space page, so a single
request delivers more of the dataset. None of this reaches variable-length data, whose values are
stored outside the chunks (see \ref subsec_cohdf5_vlen).

Two techniques are worth using in addition to, or in place of, the widely used DEFLATE compression.

- Quantization of floating-point values. Measured and modeled quantities are rarely meaningful to
  all of the digits that a floating-point number can hold. A quantization filter keeps the number
  of significant digits that the data warrants and sets the remaining bits of every value to a
  fixed pattern. The values change only beyond the retained precision, and the result compresses
  far better when a lossless compressor is applied after it. BitRound and Granular BitRound are
  filters of this kind. Quantization discards information on purpose, so the number of digits to
  keep is a decision for the producer of the data.
- Newer compression libraries, such as Zstandard, LZ4, or Blosc. Compared with DEFLATE they generally
  give a better compression ratio, faster decompression, or both.

Filters are applied when a dataset is created, with H5Pset_filter() or with the function that
belongs to a particular filter (see \ref subsec_dataset_filters and \ref H5Z_UG). Filters that are
not built into the library are provided as plugins (see \ref sec_filter_plugins). That includes the
quantization filters and the compression libraries named above. The
list of <a href="https://\PLURL/docs/RegisteredFilterPlugins.md">registered filter plugins</a> says
where each of them can be obtained. A file compressed with one of them can be read only by
applications that have the same plugin available, so a data provider should tell readers which
filters a file uses.

### Chunks and the reader's cache {#subsubsec_cohdf5_chunks_fit}

The chunk size also has to fit the unit in which the reader fetches the file:

- With the ROS3 block cache, one cache block usually covers several chunks, so a request for one
  chunk brings the chunks stored next to it. That is a gain when the neighboring chunks are needed
  next and a loss when they are not.
- With paged aggregation, the page should be at least twice the size of the largest stored chunk,
  as explained in \ref subsubsec_cohdf5_paged_size. A stored chunk as large as a page or larger is
  read with a request of its own and is not cached at all.

With cache blocks or pages of 8 MiB and chunks in the recommended range, each of them holds at least
two chunks, and usually many more once the chunks are compressed.

An existing file can be given a new chunk shape and new filters with `%h5repack`, which applies them
while it copies the file. The `-l` option sets the chunk shape and the `-f` option sets the
filters, for all datasets or for the ones that are named:

```
h5repack -l temperature:CHUNK=1x512x1024 -f temperature:GZIP=6 original.h5 rechunked.h5
```

### Chunk layout {#subsubsec_cohdf5_chunks_layout}

One request for a cache block or a page brings several chunks, and whether those are the chunks the
reader wants next depends on where the chunks are stored in the file. The library places chunks in
the order in which they are written. Nothing in the file format keeps the chunks of one dataset
together.

- A file written one dataset at a time, each from its first chunk to its last, has the chunks of
  every dataset stored next to one another and in order. This is the best arrangement for reading.
- Writing to several datasets in turn interleaves their chunks. Writing the chunks of one dataset
  out of order stores them out of order.

`%h5repack` is a simple way to put the chunks of an existing file in order. It copies one dataset at
a time, so in the output file the chunks of every dataset are stored next to one another, in the
order of the chunk index. This happens every time `%h5repack` copies a file, including when its
purpose is to consolidate the metadata or to change the file space strategy.

The access pattern matters as much as the layout. A reader that moves through a dataset in the order
in which its chunks are stored benefits most from cache blocks and pages. A selection that jumps
across the dataset, such as the values at one location over all time steps in a dataset whose chunk
shape was chosen for whole maps, touches chunks that are far apart in the file. A cache block or a
page fetched for each of them then consists mostly of data the reader did not ask for.

# Settings for reading applications {#sec_cohdf5_readers}

The layout of a file and the configuration of the application that reads it form a pair. This
section gives the reader's half for each layout.

## The ROS3 block cache {#subsec_cohdf5_readers_block}

The block cache is on by default, with cache blocks of 16 MiB in a cache of 128 MiB. A reader
usually needs to change only two things:

- Choose the cache block size for the layout of the file and the kind of reading.
  \ref subsec_cohdf5_readers_table lists the sizes.
- Keep the cache at least eight times as large as one cache block, and raise the two sizes
  together.

\ref subsec_ros3_block_cache has the function that sets both, an example, and the reasons for these
rules.

## The page buffer {#subsec_cohdf5_readers_page}

The page buffer is configured with H5Pset_page_buffer_size(). Since HDF5 2.0.0 the ROS3 driver
sets a size of 64 MiB when the application has set none, which suits a file with pages of 8 MiB.
For other page sizes, with other drivers, or with earlier versions of the library, set the size to
at least eight pages:

```c
H5FD_ros3_fapl_t ros3 = {.version = H5FD_CURR_ROS3_FAPL_T_VERSION, .authenticate = false};

hid_t fapl = H5Pcreate(H5P_FILE_ACCESS);
H5Pset_fapl_ros3(fapl, &ros3);

/* Room for eight pages of 16 MiB */
H5Pset_page_buffer_size(fapl, 128 * 1024 * 1024, 0, 0);
```

Since HDF5 1.14.4, a size smaller than one page is raised to one page, and asking for a page buffer
when opening a file that was not created with paged aggregation has no effect. In earlier versions
both are errors, so an application has to know that a file is paged, and how large its pages are,
before it sets a page buffer.

## Settings for each layout {#subsec_cohdf5_readers_table}

| File layout | Cache | Unit size | Cache size |
|---|---|---|---|
| Default layout | ROS3 block cache | Cache blocks of 24 MiB or more | At least eight cache blocks, and as much of the file size as memory allows |
| Consolidated metadata block | ROS3 block cache | Cache blocks of 8 MiB to read parts of datasets, 24 MiB or more to read whole datasets | At least eight cache blocks, and more for large files |
| Paged aggregation | Page buffer | The page size stored in the file | At least eight pages |

A metadata cache image needs no setting of its own. A library that supports it loads the image
when it opens the file, and everything else is read with the settings for the layout of the file.

## Reading a whole file into memory {#subsec_cohdf5_readers_image}

For a file small enough to fit in memory, the simplest and fastest approach avoids the question of
layout altogether. The application fetches the entire object with one request and hands the
buffer to the library as a file image (see \ref H5FIM_UG):

```c
/* buffer holds the complete file, fetched by the application with one request */
hid_t file = H5LTopen_file_image(buffer, size, H5LT_FILE_IMAGE_DONT_COPY);
```

Everything is then read from memory. This is often the most effective option for files of up to a
few hundred mebibytes that are read repeatedly.

## Reading metadata ahead of time {#subsec_cohdf5_readers_warm}

An application can also choose the moment at which metadata is read. Visiting every object of a
file once with H5Ovisit() reads all of the object headers, and H5Dchunk_iter() reads the complete
chunk index of a dataset. Afterward that metadata is in the library's metadata cache, and later
operations that need it do not wait for the network. This is useful before a part of a program
that must respond quickly.

# Choosing an approach {#sec_cohdf5_choosing}

The choice to make is between the three layouts compared below. The other features, which are the
newer chunk indexes, fixed-length datatypes and well-chosen chunks, are worthwhile with any of them.

## The main layouts compared {#subsec_cohdf5_choosing_compare}

| | Default layout with the block cache | Consolidated metadata block with the block cache | Paged aggregation with the page buffer |
|---|---|---|---|
| Work for the data provider | None | Measure the metadata, then write or repack the file | Choose a page size, then create or repack the file |
| Requests needed to read all metadata | Many, across most cache blocks of the file | One or two, at the start of the file | One for each metadata page |
| Bytes transferred | Can exceed the size of the file when the cache is smaller than the file | The fewest | Close to what the reader uses |
| Who chooses the size of each request | The reader | The reader | The writer, permanently |
| Effect on the size of the file | None | The unused part of the metadata block, typically under a mebibyte | Padding in every page |
| Can it be changed afterward | Not applicable | Yes, by repacking | Only by repacking with a new page size |
| Reader configuration | Works with defaults. Larger cache blocks and a larger cache help | Works with defaults. A cache block size chosen for the kind of reading is better | Automatic with the ROS3 driver for pages of 8 MiB, since HDF5 2.0.0 |
| Library version that provides the cache | 2.2.0 | 2.2.0 | 1.10.1 |
| Variable-length data | Scattered | Scattered | In raw data pages |

## Suggestions for common situations {#subsec_cohdf5_choosing_guide}

Files that fit comfortably in the memory of their readers, up to a few hundred
mebibytes, need the least attention. A file with the default layout, read
through a large block cache or fetched whole and opened as a file image,
performs as well as anything. Reducing the amount of metadata and avoiding
variable-length data still help.

Larger files are served best by a consolidated metadata block when their readers
use HDF5 2.2.0 or later. A reader collects all of the metadata with one or two
requests, the file hardly grows, each reader keeps the choice of its own request
size, and the layout can be changed again by repacking. In the comparisons made
so far, on files of up to about two gibibytes read from inside the cloud region,
it was also the fastest of the three layouts and transferred the fewest bytes.

Files whose readers cannot be expected to configure anything, or who use versions of the library
earlier than 2.2.0, are served well by paged aggregation with pages of 8 MiB. The arrangement
travels with the file, and from HDF5 2.0.0 the ROS3 driver reads it with no settings at all.
Readers on earlier versions, back to 1.10.1, must switch the page buffer on themselves, and no
layout helps them unless they do.

Readers who pay for the bytes they transfer benefit from the two layouts that keep the transfer
small, the consolidated metadata block and paged aggregation. A file with the default layout read
through a block cache smaller than the file is the expensive case.

Readers at very different distances from the storage, for example programs in the cloud region
together with people on home connections, are best served by a consolidated metadata block. It
leaves the request size to each reader, so each can use the cache block size that suits its
connection. With paged aggregation, one page size has to serve everyone.

Files that are produced and read by the same organization, with control over the software on both
sides, can use a metadata cache image, alone or in addition to another layout.

Files whose descriptive attributes are read routinely, by catalogs, search tools or software
that inspects every variable when it opens a file, gain the most from fixed-length attribute
values. Files that hold text or sequences of differing lengths in datasets gain the most from
storing them with fixed-length datatypes. Both are true whichever layout is chosen.

When it is unclear who the readers will be, assume that their caches are small and their settings
are the defaults, and choose paged aggregation with pages of 8 MiB. That is the layout the ROS3
driver has read well with no settings at all since HDF5 2.0.0.

# Converting existing files {#sec_cohdf5_recipe}

The tools \ref sec_cltools_h5repack and \ref sec_cltools_h5stat are enough to convert existing
files and to check the result. `%h5repack` always writes a new file and leaves the original
untouched.

## To a consolidated metadata block {#subsec_cohdf5_recipe_consolidated}

1. Decide on the options that affect the amount of metadata, such as `--low=2` for the newer chunk
   indexes, and make a first copy with exactly those options:
   ```
   h5repack --low=2 original.h5 pass1.h5
   ```
2. Read the amount of internal metadata from the `File metadata` line of the summary:
   ```
   h5stat -S pass1.h5
   ```
3. Round that amount up to the next whole mebibyte, and repeat the first command with the result as
   the metadata block size. For 5.3 MiB of metadata, a metadata block of 6 MiB is 6,291,456 bytes:
   ```
   h5repack --low=2 -M 6291456 original.h5 consolidated.h5
   ```
4. Publish `consolidated.h5` and delete `pass1.h5`.

The first copy is made only to be measured. The amount of metadata in the output of `%h5repack`
depends on the options it is given, and options such as `--low=2` or a new chunk shape can change
it many times over, so measuring `original.h5` could give a metadata block that is far too large or
too small. For the same reason, the options other than `-M` must be the same in both commands.

## To paged aggregation {#subsec_cohdf5_recipe_paged}

1. Check the chunk sizes of the datasets. The `-p -H` options of `h5dump` (see the
   \ref sec_cltools_h5dump "tool reference") show the chunk shape of every dataset, and the number
   of elements in that shape multiplied by the size of one element is the chunk size before
   compression. That size is a practical upper limit for the size of a stored chunk. The page
   should be at least twice as large as the largest of them.
2. Convert the file with the paged strategy and the page size, together with the other options you
   have decided on, such as `--low=2` for the newer chunk indexes:
   ```
   h5repack --low=2 -S PAGE -G 8388608 original.h5 paged.h5
   ```
3. Confirm the result. Running `h5stat` with the `-S` option on the new file should report the
   strategy `H5F_FSPACE_STRATEGY_PAGE` and the page size that was requested. Look at the strategy
   line and not only at the page size, because `h5stat` prints a page size for files that are not
   paged as well.

Two behaviors of the tools matter for a file that is already paged. Without file space options,
`%h5repack` carries the strategy and the page size of its input over to its output, so a new page
size has to be given explicitly. The `h5format_convert` tool removes both and returns the file to
the default strategy (see the \ref sec_cltools_h5format_convert "tool reference").

## Checking the result {#subsec_cohdf5_recipe_check}

The most direct check is to read the file from object storage and to count the requests. With the
environment variable `HDF5_ROS3_VFD_DEBUG` set, the ROS3 driver reports the requests it sends,
which shows how many there are and how many bytes they transfer for a given task (see
\ref sec_ros3_debug). Compare the original file with the converted one for the task that matters
most to your readers.

For a paged file, H5Fget_page_buffering_stats() returns the numbers of page buffer hits, misses
and bypasses, separately for metadata and for raw data. A large number of bypasses for raw data
means that chunks are as large as the page or larger and are not being cached.

# See also {#sec_cohdf5_see}

- \ref ros3_vfd
- \ref hdf5_chunking
- \ref h4_vlen_datatype "Variable-length Datatypes"
- \ref TNMDC
- \ref H5FIM_UG
- \ref sec_cltools_h5repack and \ref sec_cltools_h5stat

<hr>
Navigate back: \ref index "Main" / \ref Cookbook

/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 * Copyright by The HDF Group.                                               *
 * All rights reserved.                                                      *
 *                                                                           *
 * This file is part of HDF5.  The full HDF5 copyright notice, including     *
 * terms governing use, modification, and redistribution, is contained in    *
 * the LICENSE file, which can be found at the root of the source code       *
 * distribution tree, or in https://www.hdfgroup.org/licenses.               *
 * If you do not have access to either file, you may request a copy from     *
 * help@hdfgroup.org.                                                        *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

/*-------------------------------------------------------------------------
 *
 * Purpose: Byte cursor implementation for reading from buffers
 *
 *-------------------------------------------------------------------------
 */

#include "H5private.h"
#include "H5Fprivate.h"
#include "H5bcursor.h"

/* Uses H5F_addr_decode() to decode a haddr_t value from the byte cursor's buffer pointer. */
H5_bcursor_ret_t
H5_bcursor_decode_file_addr(H5_bcursor_t *byte_cursor, const H5F_t *f, haddr_t *file_addr_out)
{
    size_t file_addr_size = (size_t)H5F_SIZEOF_ADDR(f);
    bool   enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_addr_out);

    enough_space = byte_cursor->buf_size_unknown || (file_addr_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    H5F_addr_decode(f, &byte_cursor->buf_ptr, file_addr_out);

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= file_addr_size;

    return H5_BCURSOR_SUCCESS;
}

/* Uses H5F_addr_decode_len() with `sizeof_addr` as the first
 * argument to decode a haddr_t value from the byte cursor's
 * buffer pointer.
 */
herr_t
H5_bcursor_decode_file_addr_len(H5_bcursor_t *byte_cursor, size_t sizeof_addr, haddr_t *file_addr_out)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(file_addr_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof_addr <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    H5F_addr_decode_len(sizeof_addr, &byte_cursor->buf_ptr, file_addr_out);

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof_addr;

    return H5_BCURSOR_SUCCESS;
}

/* Uses H5F_DECODE_LENGTH() to decode a hsize_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_file_hsize(H5_bcursor_t *byte_cursor, const H5F_t *f, hsize_t *file_hsize_out)
{
    size_t file_hsize_size = (size_t)H5F_SIZEOF_SIZE(f);
    bool   enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_hsize_out);

    enough_space = byte_cursor->buf_size_unknown || (file_hsize_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    /* Check for sizes currently used by H5F_DECODE_LENGTH macro */
    if (!H5_bcursor_file_sizes_valid(file_hsize_size))
        return H5_BCURSOR_BADARGS;

    H5F_DECODE_LENGTH(f, byte_cursor->buf_ptr, *file_hsize_out);

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= file_hsize_size;

    return H5_BCURSOR_SUCCESS;
}

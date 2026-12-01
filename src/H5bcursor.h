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

#ifndef H5bcursor_H
#define H5bcursor_H

#include "H5private.h"

/* Structure for a byte cursor object */
typedef struct H5_bcursor_t {
    const uint8_t *buf_ptr;        /* Byte cursor's current pointer into its buffer         */
    const uint8_t *buf_start_ptr;  /* Pointer to start of the byte cursor's buffer          */
    size_t         buf_size;       /* Size of the byte cursor's buffer                      */
    size_t         buf_bytes_left; /* Number of bytes remaining in the byte cursor's buffer */
    bool           buf_size_known; /* Is the size of the byte cursor's buffer known?        */
} H5_bcursor_t;

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_init
 *
 * Purpose:  Initializes a byte cursor with the given buffer and buffer
 *           size.
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_init(const uint8_t *buf, size_t buf_size, H5_bcursor_t *byte_cursor);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_init_size_unknown
 *
 * Purpose:  Initializes a byte cursor with the given buffer of an unknown
 *           size. No buffer space checking will be performed during
 *           operations on the byte cursor. A byte cursor initialized with
 *           this function offers no protections when reading from buffers
 *           and is only for compatibility with existing unsafe usages of
 *           buffers.
 *
 * NOTE:     The following caveats apply to byte cursors initialized with
 *           this function:
 *           - Operations on these byte cursors will generally always
 *             succeed
 *           - H5_bcursor_get_num_bytes() returns SIZE_MAX
 *           - H5_bcursor_has_num_bytes() returns true
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_init_size_unknown(const uint8_t *buf, H5_bcursor_t *byte_cursor);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_get_buf_ptr
 *
 * Purpose:  Returns the byte cursor's current pointer into its buffer.
 *
 * Return:   Byte cursor's current pointer into its buffer
 *-------------------------------------------------------------------------
 */
static inline const uint8_t *
H5_bcursor_get_buf_ptr(const H5_bcursor_t *byte_cursor)
{
    return byte_cursor->buf_ptr;
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_get_num_bytes
 *
 * Purpose:  Returns the number of bytes remaining in the byte cursor.
 *
 * Return:   Remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline size_t
H5_bcursor_get_num_bytes(const H5_bcursor_t *byte_cursor)
{
    return byte_cursor->buf_bytes_left;
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_get_position
 *
 * Purpose:  Returns the byte cursor's current offset from the initial
 *           buffer pointer.
 *
 * Return:   Current offset from byte cursor's initial buffer pointer
 *-------------------------------------------------------------------------
 */
H5_ATTR_PURE static inline size_t
H5_bcursor_get_position(const H5_bcursor_t *byte_cursor)
{
    if (!byte_cursor->buf_size_known)
        return (size_t)(byte_cursor->buf_ptr - byte_cursor->buf_start_ptr);
    else {
        assert(byte_cursor->buf_bytes_left <= byte_cursor->buf_size);
        return (byte_cursor->buf_size - byte_cursor->buf_bytes_left);
    }
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_has_num_bytes
 *
 * Purpose:  Returns whether the byte cursor has the specified amount of
 *           bytes remaining.
 *
 * Return:   true if the byte cursor has the specified number of bytes
 *           remaining
 *           false otherwise
 *-------------------------------------------------------------------------
 */
static inline bool
H5_bcursor_has_num_bytes(const H5_bcursor_t *byte_cursor, size_t num_bytes)
{
    return (num_bytes <= byte_cursor->buf_bytes_left);
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_split
 *
 * Purpose:  Returns a copy of the given byte cursor which has the
 *           specified length. The new byte cursor begins at the given byte
 *           cursor's current buffer pointer. Fails if `len` is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_split(const H5_bcursor_t *byte_cursor, size_t len, H5_bcursor_t *byte_cursor_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_memcmp
 *
 * Purpose:  Performs memcmp() using the byte cursor's buffer pointer as
 *           the first argument. The return value of memcmp() is returned
 *           in `cmp_ret`.
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_memcmp(const H5_bcursor_t *byte_cursor, const void *cmp_buf, size_t cmp_size,
                                int *cmp_ret);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_strnlen
 *
 * Purpose:  Performs strnlen() using the byte cursor's buffer pointer as
 *           the first argument. If `maxlen` is greater than the number of
 *           bytes remaining in the byte cursor, strnlen() will only
 *           search the remaining number of bytes in the byte cursor at
 *           most.
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   Return value of strnlen()
 *-------------------------------------------------------------------------
 */
static inline size_t
H5_bcursor_strnlen(const H5_bcursor_t *byte_cursor, size_t maxlen)
{
    size_t num_bytes_to_search = 0;

    num_bytes_to_search = (maxlen <= byte_cursor->buf_bytes_left) ? maxlen : byte_cursor->buf_bytes_left;

    return strnlen((const char *)byte_cursor->buf_ptr, num_bytes_to_search);
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_strncpy
 *
 * Purpose:  Performs strncpy() using the byte cursor's buffer pointer as
 *           the second argument. Fails if `size` is greater than the
 *           remaining number of bytes in the byte cursor.
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_strncpy(const H5_bcursor_t *byte_cursor, char *dest, size_t size);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_strndup
 *
 * Purpose:  Performs H5MM_strndup() using the byte cursor's buffer pointer
 *           as the first argument. Fails if `size` is greater than the
 *           remaining number of bytes in the byte cursor. The caller
 *           should free the returned pointer with H5MM_free().
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   Return value of H5MM_strndup()
 *           NULL on failure
 *-------------------------------------------------------------------------
 */
H5_DLL char *H5_bcursor_strndup(const H5_bcursor_t *byte_cursor, size_t size) H5_ATTR_MALLOC;

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_read
 *
 * Purpose:  Reads `num_bytes` bytes from the byte cursor's buffer pointer
 *           and copies them into `buf_out` with memcpy(). Fails if
 *           `num_bytes` is greater than the remaining number of bytes in
 *           the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `num_bytes` bytes
 *           on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_read(H5_bcursor_t *byte_cursor, size_t num_bytes, void *buf_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_skip
 *
 * Purpose:  Advances the byte cursor's buffer pointer by `num_bytes`.
 *           Fails if `num_bytes` is greater than the remaining number of
 *           bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `num_bytes` bytes
 *           on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_skip(H5_bcursor_t *byte_cursor, size_t num_bytes);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_seek
 *
 * Purpose:  Sets the byte cursor's buffer pointer to the specified offset
 *           from its initial buffer pointer. Fails if `offset` is greater
 *           than the byte cursor's buffer size.
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_seek(H5_bcursor_t *byte_cursor, size_t offset);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_u16
 *
 * Purpose:  Uses UINT16DECODE() to decode a uint16_t value from the byte
 *           cursor's buffer pointer. Fails if sizeof(uint16_t) is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by sizeof(uint16_t)
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_u16(H5_bcursor_t *byte_cursor, uint16_t *u16_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_u32
 *
 * Purpose:  Uses UINT32DECODE() to decode a uint32_t value from the byte
 *           cursor's buffer pointer. Fails if sizeof(uint32_t) is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by sizeof(uint32_t)
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_u32(H5_bcursor_t *byte_cursor, uint32_t *u32_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_var_u32
 *
 * Purpose:  Uses UINT32DECODE_VAR() to decode a variable-sized value from
 *           the byte cursor's buffer pointer into a uint32_t buffer. Fails
 *           if `size` is greater than the remaining number of bytes in the
 *           byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `size` bytes on
 *           success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_var_u32(H5_bcursor_t *byte_cursor, size_t size, uint32_t *u32_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_u64
 *
 * Purpose:  Uses UINT64DECODE() to decode a uint64_t value from the byte
 *           cursor's buffer pointer. Fails if sizeof(uint64_t) is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by sizeof(uint64_t)
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_u64(H5_bcursor_t *byte_cursor, uint64_t *u64_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_var_u64
 *
 * Purpose:  Uses UINT64DECODE_VAR() to decode a variable-sized value from
 *           the byte cursor's buffer pointer into a uint64_t buffer. Fails
 *           if `size` is greater than the remaining number of bytes in the
 *           byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `size` bytes on
 *           success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_var_u64(H5_bcursor_t *byte_cursor, size_t size, uint64_t *u64_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_i32
 *
 * Purpose:  Uses INT32DECODE() to decode a int32_t value from the byte
 *           cursor's buffer pointer. Fails if sizeof(int32_t) is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by sizeof(int32_t)
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_i32(H5_bcursor_t *byte_cursor, int32_t *i32_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_i64
 *
 * Purpose:  Uses INT64DECODE() to decode a int64_t value from the byte
 *           cursor's buffer pointer. Fails if sizeof(int64_t) is greater
 *           than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by sizeof(int64_t)
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_i64(H5_bcursor_t *byte_cursor, int64_t *i64_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_file_addr
 *
 * Purpose:  Uses H5F_addr_decode() to decode a haddr_t value from the byte
 *           cursor's buffer pointer. Fails if H5F_sizeof_addr(`f`) is
 *           greater than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by
 *           H5F_sizeof_addr(`f`) bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_file_addr(H5_bcursor_t *byte_cursor, const H5F_t *f, haddr_t *file_addr_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_file_addr_len
 *
 * Purpose:  Uses H5F_addr_decode_len() with `sizeof_addr` as the first
 *           argument to decode a haddr_t value from the byte cursor's
 *           buffer pointer. Fails if `sizeof_addr` is greater than the
 *           remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `sizeof_addr`
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_file_addr_len(H5_bcursor_t *byte_cursor, size_t sizeof_addr,
                                              haddr_t *file_addr_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_file_hsize
 *
 * Purpose:  Uses H5F_DECODE_LENGTH() to decode a hsize_t value from the
 *           byte cursor's buffer pointer. Fails if H5F_sizeof_size(`f`) is
 *           greater than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by
 *           H5F_sizeof_size(`f`) bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_file_hsize(H5_bcursor_t *byte_cursor, const H5F_t *f,
                                           hsize_t *file_hsize_out);

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_len
 *
 * Purpose:  Uses H5_DECODE_LENGTH_LEN() with `sizeof_len` as the third
 *           argument to decode a variable-sized value from the byte
 *           cursor's buffer pointer into a size_t buffer. Fails if
 *           `sizeof_len` is greater than the remaining number of bytes in
 *           the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by `sizeof_len`
 *           bytes on success
 *
 * Return:   Non-negative on success/negative on failure
 *-------------------------------------------------------------------------
 */
H5_DLL herr_t H5_bcursor_decode_len(H5_bcursor_t *byte_cursor, size_t sizeof_len, size_t *len_out);

#endif /* H5bcursor_H */

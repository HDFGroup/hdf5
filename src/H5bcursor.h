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

#ifndef H5bcursor_H
#define H5bcursor_H

#include "H5private.h"
#include "H5encode.h"
#include "H5Fprivate.h"
#include "H5MMprivate.h"

/* Structure for a byte cursor object */
struct H5_bcursor_t {
    const uint8_t *buf_ptr;          /* Byte cursor's current pointer into its buffer         */
    const uint8_t *buf_start_ptr;    /* Pointer to start of the byte cursor's buffer          */
    size_t         buf_size;         /* Size of the byte cursor's buffer                      */
    size_t         buf_bytes_left;   /* Number of bytes remaining in the byte cursor's buffer */
    bool           buf_size_unknown; /* Is the size of the byte cursor's buffer unknown?      */
};

/* Return values for H5_bcursor_t operations */
typedef enum {
    H5_BCURSOR_NOSPACE  = -3,
    H5_BCURSOR_BADARGS  = -2,
    H5_BCURSOR_OVERFLOW = -1,
    H5_BCURSOR_SUCCESS  = 0,
} H5_bcursor_ret_t;

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_file_sizes_valid
 *
 * Purpose:  Checks whether a given "size of file sizes" value is valid for
 *           use in byte cursor operations.
 *
 * Return:   true / false
 *-------------------------------------------------------------------------
 */
static inline bool
H5_bcursor_file_sizes_valid(size_t file_sizes)
{
    return (file_sizes == 2 || file_sizes == 4 || file_sizes == 8);
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_init
 *
 * Purpose:  Initializes a byte cursor with the given buffer and buffer
 *           size.
 *
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_BADARGS if `buf` is NULL
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_init(const uint8_t *buf, size_t buf_size, H5_bcursor_t *byte_cursor)
{
    assert(byte_cursor);

    if (!buf)
        return H5_BCURSOR_BADARGS;

    byte_cursor->buf_ptr          = buf;
    byte_cursor->buf_start_ptr    = buf;
    byte_cursor->buf_size         = buf_size;
    byte_cursor->buf_bytes_left   = buf_size;
    byte_cursor->buf_size_unknown = false;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_BADARGS if `buf` is NULL
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_init_size_unknown(const uint8_t *buf, H5_bcursor_t *byte_cursor)
{
    H5_bcursor_ret_t ret_value;

    assert(byte_cursor);

    ret_value = H5_bcursor_init(buf, SIZE_MAX, byte_cursor);
    if (ret_value >= 0)
        byte_cursor->buf_size_unknown = true;

    return ret_value;
}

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
    if (byte_cursor->buf_size_unknown)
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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `len` is greater than the remaining
 *           number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_split(const H5_bcursor_t *byte_cursor, size_t len, H5_bcursor_t *byte_cursor_out)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(byte_cursor_out);

    enough_space = byte_cursor->buf_size_unknown || (len <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    return H5_bcursor_init(byte_cursor->buf_ptr, len, byte_cursor_out);
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_memcmp
 *
 * Purpose:  Performs memcmp() using the byte cursor's buffer pointer as
 *           the first argument. The return value of memcmp() is returned
 *           in `cmp_ret`. Fails if `cmp_size` is non-zero and greater than
 *           the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Does NOT advance byte cursor's buffer pointer
 *
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `cmp_size` is non-zero and greater than
 *           the remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_memcmp(const H5_bcursor_t *byte_cursor, const void *cmp_buf, size_t cmp_size, int *cmp_ret)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(cmp_buf);
    assert(cmp_ret);

    if (cmp_size == 0) {
        *cmp_ret = 0;
        return H5_BCURSOR_SUCCESS;
    }

    enough_space = byte_cursor->buf_size_unknown || (cmp_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    *cmp_ret = memcmp(byte_cursor->buf_ptr, cmp_buf, cmp_size);

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `size` is greater than the remaining
 *           number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_strncpy(const H5_bcursor_t *byte_cursor, char *dest, size_t size)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(dest);

    enough_space = byte_cursor->buf_size_unknown || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    strncpy(dest, (const char *)byte_cursor->buf_ptr, size);

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `size` is greater than the remaining
 *           number of bytes in the byte cursor
 *           H5_BCURSOR_NOSPACE if memory couldn't be allocated for the
 *           duplicate string
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_strndup(const H5_bcursor_t *byte_cursor, size_t size, char **str_out)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(str_out);

    enough_space = byte_cursor->buf_size_unknown || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    *str_out = H5MM_strndup((const char *)byte_cursor->buf_ptr, size);
    if (NULL == *str_out)
        return H5_BCURSOR_NOSPACE;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `num_bytes` is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_read(H5_bcursor_t *restrict byte_cursor, size_t num_bytes, void *restrict buf_out)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(buf_out);

    enough_space = byte_cursor->buf_size_unknown || (num_bytes <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    memcpy(buf_out, byte_cursor->buf_ptr, num_bytes);
    byte_cursor->buf_ptr += num_bytes;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= num_bytes;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `num_bytes` is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_skip(H5_bcursor_t *byte_cursor, size_t num_bytes)
{
    bool enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);

    enough_space = byte_cursor->buf_size_unknown || (num_bytes <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    byte_cursor->buf_ptr += num_bytes;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= num_bytes;

    return H5_BCURSOR_SUCCESS;
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_seek
 *
 * Purpose:  Sets the byte cursor's buffer pointer to the specified offset
 *           from its initial buffer pointer. Fails if `offset` is greater
 *           than the byte cursor's buffer size.
 *
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `offset` is greater than the byte
 *           cursor's buffer size.
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_seek(H5_bcursor_t *byte_cursor, size_t offset)
{
    assert(byte_cursor && byte_cursor->buf_ptr);

    /* Last offset is 1 past the end when no bytes are left in buffer */
    if (offset > byte_cursor->buf_size)
        return H5_BCURSOR_OVERFLOW;

    byte_cursor->buf_ptr = byte_cursor->buf_start_ptr + offset;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left = byte_cursor->buf_size - offset;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if sizeof(uint16_t) is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
#ifndef __NVCOMPILER
static inline H5_bcursor_ret_t
H5_bcursor_decode_u16(H5_bcursor_t *restrict byte_cursor, uint16_t *restrict u16_out)
{
    uint16_t tmp_u16;
    bool     enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u16_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(uint16_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    UINT16DECODE(byte_cursor->buf_ptr, tmp_u16);
    *u16_out = tmp_u16;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(uint16_t);

    return H5_BCURSOR_SUCCESS;
}
#else /* Work around an optimization bug in NVHPC nvc compiler (at least version 26.9 and 26.11) */
static inline H5_bcursor_ret_t
H5_bcursor_decode_u16(H5_bcursor_t *byte_cursor, uint16_t *restrict u16_out)
{
    const uint8_t *p;
    uint16_t       tmp_u16;
    bool           enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u16_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(uint16_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    p = byte_cursor->buf_ptr;
    UINT16DECODE(p, tmp_u16);
    byte_cursor->buf_ptr += sizeof(uint16_t);
    *u16_out = tmp_u16;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(uint16_t);

    return H5_BCURSOR_SUCCESS;
}
#endif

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if sizeof(uint32_t) is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
#ifndef __NVCOMPILER
static inline H5_bcursor_ret_t
H5_bcursor_decode_u32(H5_bcursor_t *restrict byte_cursor, uint32_t *restrict u32_out)
{
    uint32_t tmp_u32;
    bool     enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u32_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(uint32_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    UINT32DECODE(byte_cursor->buf_ptr, tmp_u32);
    *u32_out = tmp_u32;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(uint32_t);

    return H5_BCURSOR_SUCCESS;
}
#else /* Work around an optimization bug in NVHPC nvc compiler (at least version 26.9 and 26.11) */
static inline H5_bcursor_ret_t
H5_bcursor_decode_u32(H5_bcursor_t *byte_cursor, uint32_t *restrict u32_out)
{
    const uint8_t *p;
    uint32_t       tmp_u32;
    bool           enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u32_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(uint32_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    p = byte_cursor->buf_ptr;
    UINT32DECODE(p, tmp_u32);
    byte_cursor->buf_ptr += sizeof(uint32_t);
    *u32_out = tmp_u32;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(uint32_t);

    return H5_BCURSOR_SUCCESS;
}
#endif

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `size` is greater than the remaining
 *           number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_var_u32(H5_bcursor_t *restrict byte_cursor, size_t size, uint32_t *restrict u32_out)
{
    uint32_t tmp_u32;
    bool     enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u32_out);

    enough_space = byte_cursor->buf_size_unknown || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    UINT32DECODE_VAR(byte_cursor->buf_ptr, tmp_u32, size);
    *u32_out = tmp_u32;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= size;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if sizeof(uint64_t) is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_u64(H5_bcursor_t *restrict byte_cursor, uint64_t *restrict u64_out)
{
    uint64_t tmp_u64;
    bool     enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u64_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(uint64_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    UINT64DECODE(byte_cursor->buf_ptr, tmp_u64);
    *u64_out = tmp_u64;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(uint64_t);

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `size` is greater than the remaining
 *           number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_var_u64(H5_bcursor_t *restrict byte_cursor, size_t size, uint64_t *restrict u64_out)
{
    uint64_t tmp_u64;
    bool     enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u64_out);

    enough_space = byte_cursor->buf_size_unknown || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    UINT64DECODE_VAR(byte_cursor->buf_ptr, tmp_u64, size);
    *u64_out = tmp_u64;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= size;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if sizeof(int32_t) is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_i32(H5_bcursor_t *restrict byte_cursor, int32_t *restrict i32_out)
{
    int32_t tmp_i32;
    bool    enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(i32_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(int32_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    INT32DECODE(byte_cursor->buf_ptr, tmp_i32);
    *i32_out = tmp_i32;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(int32_t);

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if sizeof(int64_t) is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_i64(H5_bcursor_t *restrict byte_cursor, int64_t *restrict i64_out)
{
    int64_t tmp_i64;
    bool    enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(i64_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof(int64_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    INT64DECODE(byte_cursor->buf_ptr, tmp_i64);
    *i64_out = tmp_i64;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof(int64_t);

    return H5_BCURSOR_SUCCESS;
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_file_addr
 *
 * Purpose:  Uses H5F_addr_decode() to decode a haddr_t value from the byte
 *           cursor's buffer pointer. Fails if H5F_SIZEOF_ADDR(`f`) is
 *           greater than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by
 *           H5F_SIZEOF_ADDR(`f`) bytes on success
 *
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if H5F_SIZEOF_ADDR(`f`) is greater than
 *           the remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_file_addr(H5_bcursor_t *restrict byte_cursor, const H5F_t *f, haddr_t *file_addr_out)
{
    haddr_t tmp_haddr;
    size_t  file_addr_size = (size_t)H5F_SIZEOF_ADDR(f);
    bool    enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_addr_out);

    enough_space = byte_cursor->buf_size_unknown || (file_addr_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    H5F_addr_decode(f, &byte_cursor->buf_ptr, &tmp_haddr);
    *file_addr_out = tmp_haddr;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= file_addr_size;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `sizeof_addr` is greater than the
 *           remaining number of bytes in the byte cursor
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_file_addr_len(H5_bcursor_t *restrict byte_cursor, size_t sizeof_addr,
                                haddr_t *restrict file_addr_out)
{
    haddr_t tmp_haddr;
    bool    enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(file_addr_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof_addr <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    H5F_addr_decode_len(sizeof_addr, &byte_cursor->buf_ptr, &tmp_haddr);
    *file_addr_out = tmp_haddr;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof_addr;

    return H5_BCURSOR_SUCCESS;
}

/*-------------------------------------------------------------------------
 * Function: H5_bcursor_decode_file_hsize
 *
 * Purpose:  Uses H5F_DECODE_LENGTH() to decode a hsize_t value from the
 *           byte cursor's buffer pointer. Fails if H5F_SIZEOF_SIZE(`f`) is
 *           greater than the remaining number of bytes in the byte cursor.
 *
 * NOTE:     Advances the byte cursor's buffer pointer by
 *           H5F_SIZEOF_SIZE(`f`) bytes on success
 *
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if H5F_SIZEOF_SIZE(`f`) is greater than
 *           the remaining number of bytes in the byte cursor
 *           H5_BCURSOR_BADARGS if H5F_SIZEOF_SIZE(`f`) is not equal to
 *           2, 4, or 8
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_file_hsize(H5_bcursor_t *restrict byte_cursor, const H5F_t *f, hsize_t *file_hsize_out)
{
    hsize_t tmp_hsize       = 0;
    size_t  file_hsize_size = (size_t)H5F_SIZEOF_SIZE(f);
    bool    enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_hsize_out);

    enough_space = byte_cursor->buf_size_unknown || (file_hsize_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    /* Check for sizes currently used by H5F_DECODE_LENGTH macro */
    if (!H5_bcursor_file_sizes_valid(file_hsize_size))
        return H5_BCURSOR_BADARGS;

    H5F_DECODE_LENGTH(f, byte_cursor->buf_ptr, tmp_hsize);
    *file_hsize_out = tmp_hsize;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= file_hsize_size;

    return H5_BCURSOR_SUCCESS;
}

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
 * Return:   H5_BCURSOR_SUCCESS on success
 *           H5_BCURSOR_OVERFLOW if `sizeof_len` is greater than the
 *           remaining number of bytes in the byte cursor
 *           H5_BCURSOR_BADARGS if `sizeof_len` is not equal to 2, 4, or 8
 *-------------------------------------------------------------------------
 */
static inline H5_bcursor_ret_t
H5_bcursor_decode_len(H5_bcursor_t *restrict byte_cursor, size_t sizeof_len, size_t *restrict len_out)
{
    size_t tmp_val = 0;
    bool   enough_space;

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(len_out);

    enough_space = byte_cursor->buf_size_unknown || (sizeof_len <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        return H5_BCURSOR_OVERFLOW;

    /* Check for sizes currently used by H5_DECODE_LENGTH_LEN macro */
    if (!H5_bcursor_file_sizes_valid(sizeof_len))
        return H5_BCURSOR_BADARGS;

    H5_DECODE_LENGTH_LEN(byte_cursor->buf_ptr, tmp_val, sizeof_len);
    *len_out = tmp_val;

    if (!byte_cursor->buf_size_unknown)
        byte_cursor->buf_bytes_left -= sizeof_len;

    return H5_BCURSOR_SUCCESS;
}

#endif /* H5bcursor_H */

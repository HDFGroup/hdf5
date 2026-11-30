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

#include "H5module.h" /* This source code file is part of the H5 module */

#include "H5private.h"
#include "H5bcursor.h"

/* Initializes a byte cursor with the given buffer and buffer size. */
herr_t
H5_bcursor_init(const uint8_t *buf, size_t buf_size, H5_bcursor_t *byte_cursor)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    if (!buf)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "buffer cannot be NULL");
    if (!byte_cursor)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "byte cursor pointer cannot be NULL");

    byte_cursor->buf_ptr        = buf;
    byte_cursor->buf_start_ptr  = buf;
    byte_cursor->buf_size       = buf_size;
    byte_cursor->buf_bytes_left = buf_size;
    byte_cursor->buf_size_known = true;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Initializes a byte cursor with the given buffer of an unknown size. */
herr_t
H5_bcursor_init_size_unknown(const uint8_t *buf, H5_bcursor_t *byte_cursor)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    if (H5_bcursor_init(buf, SIZE_MAX, byte_cursor) < 0)
        HGOTO_ERROR(H5E_ARGS, H5E_CANTINIT, FAIL, "can't initialize byte cursor");

    byte_cursor->buf_size_known = false;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Returns the byte cursor's current pointer into its buffer. */
H5_ATTR_PURE const uint8_t *
H5_bcursor_get_buf_ptr(const H5_bcursor_t *byte_cursor)
{
    FUNC_ENTER_NOAPI_NOINIT_NOERR

    FUNC_LEAVE_NOAPI(byte_cursor->buf_ptr)
}

/* Returns the number of bytes remaining in the byte cursor. */
H5_ATTR_PURE size_t
H5_bcursor_get_num_bytes(const H5_bcursor_t *byte_cursor)
{
    FUNC_ENTER_NOAPI_NOINIT_NOERR

    FUNC_LEAVE_NOAPI(byte_cursor->buf_bytes_left)
}

/* Returns the byte cursor's current offset from the initial buffer pointer. */
H5_ATTR_PURE size_t
H5_bcursor_get_position(const H5_bcursor_t *byte_cursor)
{
    size_t ret_value = 0;

    FUNC_ENTER_NOAPI_NOINIT_NOERR

    if (!byte_cursor->buf_size_known)
        ret_value = (size_t)(byte_cursor->buf_ptr - byte_cursor->buf_start_ptr);
    else {
        assert(byte_cursor->buf_bytes_left <= byte_cursor->buf_size);
        ret_value = (byte_cursor->buf_size - byte_cursor->buf_bytes_left);
    }

    FUNC_LEAVE_NOAPI(ret_value)
}

/* Returns whether the byte cursor has the specified amount of bytes remaining. */
H5_ATTR_PURE bool
H5_bcursor_has_num_bytes(const H5_bcursor_t *byte_cursor, size_t num_bytes)
{
    FUNC_ENTER_NOAPI_NOINIT_NOERR

    FUNC_LEAVE_NOAPI((num_bytes <= byte_cursor->buf_bytes_left))
}

/* Returns a copy of the given byte cursor which has the specified length. */
herr_t
H5_bcursor_split(const H5_bcursor_t *byte_cursor, size_t len, H5_bcursor_t *byte_cursor_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(byte_cursor_out);

    enough_space = !byte_cursor->buf_size_known || (len <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    return H5_bcursor_init(byte_cursor->buf_ptr, len, byte_cursor_out);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Performs memcmp() using the byte cursor's buffer pointer as the first argument. */
herr_t
H5_bcursor_memcmp(const H5_bcursor_t *byte_cursor, const void *cmp_buf, size_t cmp_size, int *cmp_ret)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(cmp_buf);
    assert(cmp_ret);

    if (cmp_size == 0) {
        *cmp_ret = 0;
        HGOTO_DONE(SUCCEED);
    }

    enough_space = !byte_cursor->buf_size_known || (cmp_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    *cmp_ret = memcmp(byte_cursor->buf_ptr, cmp_buf, cmp_size);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Performs strnlen() using the byte cursor's buffer pointer as the first argument. */
H5_ATTR_PURE size_t
H5_bcursor_strnlen(const H5_bcursor_t *byte_cursor, size_t maxlen)
{
    size_t num_bytes_to_search = 0;

    FUNC_ENTER_NOAPI_NOINIT_NOERR

    num_bytes_to_search = (maxlen <= byte_cursor->buf_bytes_left) ? maxlen : byte_cursor->buf_bytes_left;

    FUNC_LEAVE_NOAPI(strnlen((const char *)byte_cursor->buf_ptr, num_bytes_to_search))
}

/* Performs strncpy() using the byte cursor's buffer pointer as the second argument. */
herr_t
H5_bcursor_strncpy(const H5_bcursor_t *byte_cursor, char *dest, size_t size)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(dest);

    enough_space = !byte_cursor->buf_size_known || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    strncpy(dest, (const char *)byte_cursor->buf_ptr, size);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Performs H5MM_strndup() using the byte cursor's buffer pointer as the first argument. */
char *
H5_bcursor_strndup(const H5_bcursor_t *byte_cursor, size_t size)
{
    bool  enough_space;
    char *ret_value = NULL;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);

    enough_space = !byte_cursor->buf_size_known || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, NULL, "not enough space left in buffer");

    ret_value = H5MM_strndup((const char *)byte_cursor->buf_ptr, size);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Reads `num_bytes` bytes from the byte cursor's buffer pointer and
 * copies them into `buf_out` with memcpy().
 */
herr_t
H5_bcursor_read(H5_bcursor_t *byte_cursor, size_t num_bytes, void *buf_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(buf_out);

    enough_space = !byte_cursor->buf_size_known || (num_bytes <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    memcpy(buf_out, byte_cursor->buf_ptr, num_bytes);
    byte_cursor->buf_ptr += num_bytes;

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= num_bytes;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Advances the byte cursor's buffer pointer by `num_bytes`. */
herr_t
H5_bcursor_skip(H5_bcursor_t *byte_cursor, size_t num_bytes)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);

    enough_space = !byte_cursor->buf_size_known || (num_bytes <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    byte_cursor->buf_ptr += num_bytes;

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= num_bytes;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Sets the byte cursor's buffer pointer to the specified offset from its initial buffer pointer. */
herr_t
H5_bcursor_seek(H5_bcursor_t *byte_cursor, size_t offset)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);

    /* Last offset is 1 past the end when no bytes are left in buffer */
    if (offset > byte_cursor->buf_size)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "offset exceeds buffer size");

    byte_cursor->buf_ptr = byte_cursor->buf_start_ptr + offset;

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left = byte_cursor->buf_size - offset;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses UINT16DECODE() to decode a uint16_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_u16(H5_bcursor_t *byte_cursor, uint16_t *u16_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u16_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof(uint16_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    UINT16DECODE(byte_cursor->buf_ptr, *u16_out);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof(uint16_t);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses UINT32DECODE() to decode a uint32_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_u32(H5_bcursor_t *byte_cursor, uint32_t *u32_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u32_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof(uint32_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    UINT32DECODE(byte_cursor->buf_ptr, *u32_out);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof(uint32_t);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses UINT32DECODE_VAR() to decode a variable-sized value from
 * the byte cursor's buffer pointer into a uint32_t buffer.
 */
herr_t
H5_bcursor_decode_var_u32(H5_bcursor_t *byte_cursor, size_t size, uint32_t *u32_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u32_out);

    enough_space = !byte_cursor->buf_size_known || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    UINT32DECODE_VAR(byte_cursor->buf_ptr, (*u32_out), size);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= size;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses UINT64DECODE() to decode a uint64_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_u64(H5_bcursor_t *byte_cursor, uint64_t *u64_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u64_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof(uint64_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    UINT64DECODE(byte_cursor->buf_ptr, (*u64_out));

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof(uint64_t);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses UINT64DECODE_VAR() to decode a variable-sized value from
 * the byte cursor's buffer pointer into a uint64_t buffer.
 */
herr_t
H5_bcursor_decode_var_u64(H5_bcursor_t *byte_cursor, size_t size, uint64_t *u64_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(u64_out);

    enough_space = !byte_cursor->buf_size_known || (size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    UINT64DECODE_VAR(byte_cursor->buf_ptr, (*u64_out), size);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= size;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses INT32DECODE() to decode a int32_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_i32(H5_bcursor_t *byte_cursor, int32_t *i32_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(i32_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof(int32_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    INT32DECODE(byte_cursor->buf_ptr, (*i32_out));

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof(int32_t);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses INT64DECODE() to decode a int64_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_i64(H5_bcursor_t *byte_cursor, int64_t *i64_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(i64_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof(int64_t) <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    INT64DECODE(byte_cursor->buf_ptr, (*i64_out));

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof(int64_t);

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses H5F_addr_decode() to decode a haddr_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_file_addr(H5_bcursor_t *byte_cursor, const H5F_t *f, haddr_t *file_addr_out)
{
    size_t file_addr_size = (size_t)H5F_sizeof_addr(f);
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_addr_out);

    enough_space = !byte_cursor->buf_size_known || (file_addr_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    H5F_addr_decode(f, &byte_cursor->buf_ptr, file_addr_out);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= file_addr_size;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses H5F_addr_decode_len() with `sizeof_addr` as the first
 * argument to decode a haddr_t value from the byte cursor's
 * buffer pointer.
 */
herr_t
H5_bcursor_decode_file_addr_len(H5_bcursor_t *byte_cursor, size_t sizeof_addr, haddr_t *file_addr_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(file_addr_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof_addr <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    H5F_addr_decode_len(sizeof_addr, &byte_cursor->buf_ptr, file_addr_out);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof_addr;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses H5F_DECODE_LENGTH() to decode a hsize_t value from the byte cursor's buffer pointer. */
herr_t
H5_bcursor_decode_file_hsize(H5_bcursor_t *byte_cursor, const H5F_t *f, hsize_t *file_hsize_out)
{
    size_t file_hsize_size = (size_t)H5F_sizeof_size(f);
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(f);
    assert(file_hsize_out);

    enough_space = !byte_cursor->buf_size_known || (file_hsize_size <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    H5F_DECODE_LENGTH(f, byte_cursor->buf_ptr, *file_hsize_out);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= file_hsize_size;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/* Uses H5_DECODE_LENGTH_LEN() with `sizeof_len` as the third
 * argument to decode a variable-sized value from the byte
 * cursor's buffer pointer into a size_t buffer.
 */
herr_t
H5_bcursor_decode_len(H5_bcursor_t *byte_cursor, size_t sizeof_len, size_t *len_out)
{
    bool   enough_space;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI_NOINIT

    assert(byte_cursor && byte_cursor->buf_ptr);
    assert(len_out);

    enough_space = !byte_cursor->buf_size_known || (sizeof_len <= byte_cursor->buf_bytes_left);
    if (!enough_space)
        HGOTO_ERROR(H5E_ARGS, H5E_OVERFLOW, FAIL, "not enough space left in buffer");

    H5_DECODE_LENGTH_LEN(byte_cursor->buf_ptr, (*len_out), sizeof_len);

    if (byte_cursor->buf_size_known)
        byte_cursor->buf_bytes_left -= sizeof_len;

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

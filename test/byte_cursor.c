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

/*
 * Purpose: Test the byte cursor implementation.
 */

#include "H5private.h"

#define H5F_FRIEND
#include "H5Fpkg.h"

#include "h5test.h"

/* Include after other headers due to circular dependencies */
#include "H5bcursor.h"

#define BYTE_CURSOR_TEST_COMMON_SIZE   10
#define BYTE_CURSOR_TEST_ENC_DEC_NELEM 7

static herr_t
test_H5_bcursor_init(void)
{
    H5_bcursor_t byte_cursor;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    herr_t       ret;

    TESTING("H5_bcursor_init()");

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_init(NULL, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    ret = H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor);
    if (ret < 0)
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_init_size_unknown(void)
{
    H5_bcursor_t byte_cursor;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    herr_t       ret;

    TESTING("H5_bcursor_init_size_unknown()");

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_init_size_unknown(NULL, &byte_cursor);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    ret = H5_bcursor_init_size_unknown(buf, &byte_cursor);
    if (ret < 0)
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_get_buf_ptr(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_get_buf_ptr()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_get_buf_ptr(&byte_cursor) != buf)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&byte_cursor_size_unknown) != buf)
        FAIL_STACK_ERROR;

    if (H5_bcursor_skip(&byte_cursor, 5) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_skip(&byte_cursor_size_unknown, 5) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_get_buf_ptr(&byte_cursor) != buf + 5)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&byte_cursor_size_unknown) != buf + 5)
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_get_num_bytes(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_get_num_bytes()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_get_num_bytes(&byte_cursor) != BYTE_CURSOR_TEST_COMMON_SIZE)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_num_bytes(&byte_cursor_size_unknown) != SIZE_MAX)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++) {
        if (H5_bcursor_skip(&byte_cursor, 1) < 0)
            FAIL_STACK_ERROR;
        if (H5_bcursor_skip(&byte_cursor_size_unknown, 1) < 0)
            FAIL_STACK_ERROR;

        if (H5_bcursor_get_num_bytes(&byte_cursor) != BYTE_CURSOR_TEST_COMMON_SIZE - i - 1)
            FAIL_STACK_ERROR;
        if (H5_bcursor_get_num_bytes(&byte_cursor_size_unknown) != SIZE_MAX)
            FAIL_STACK_ERROR;
    }

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_get_position(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_get_position()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_get_position(&byte_cursor) != 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor_size_unknown) != 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++) {
        if (H5_bcursor_skip(&byte_cursor, 1) < 0)
            FAIL_STACK_ERROR;
        if (H5_bcursor_skip(&byte_cursor_size_unknown, 1) < 0)
            FAIL_STACK_ERROR;

        if (H5_bcursor_get_position(&byte_cursor) != i + 1)
            FAIL_STACK_ERROR;
        if (H5_bcursor_get_position(&byte_cursor_size_unknown) != i + 1)
            FAIL_STACK_ERROR;
    }

    if (H5_bcursor_seek(&byte_cursor, 1) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_seek(&byte_cursor_size_unknown, 1) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_get_position(&byte_cursor) != 1)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor_size_unknown) != 1)
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_has_num_bytes(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_has_num_bytes()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (!H5_bcursor_has_num_bytes(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE))
        FAIL_STACK_ERROR;
    if (!H5_bcursor_has_num_bytes(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE))
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++) {
        if (H5_bcursor_skip(&byte_cursor, 1) < 0)
            FAIL_STACK_ERROR;
        if (H5_bcursor_skip(&byte_cursor_size_unknown, 1) < 0)
            FAIL_STACK_ERROR;

        if (!H5_bcursor_has_num_bytes(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - i - 1))
            FAIL_STACK_ERROR;
        if (!H5_bcursor_has_num_bytes(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - i - 1))
            FAIL_STACK_ERROR;
    }

    if (H5_bcursor_has_num_bytes(&byte_cursor, 1))
        FAIL_STACK_ERROR;
    if (!H5_bcursor_has_num_bytes(&byte_cursor_size_unknown, 1))
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_split(void)
{
    H5_bcursor_ret_t ret;
    H5_bcursor_t     byte_cursor;
    H5_bcursor_t     byte_cursor_size_unknown;
    H5_bcursor_t     sub_cursor;
    uint8_t          buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    uint8_t          ref_buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_split()");

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        buf[i] = (uint8_t)i;

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_split(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE + 1, &sub_cursor);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    if (H5_bcursor_split(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE + 1, &sub_cursor) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_split(&byte_cursor, SIZE_MAX, &sub_cursor);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    if (H5_bcursor_split(&byte_cursor_size_unknown, SIZE_MAX, &sub_cursor) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_split(&byte_cursor, H5_bcursor_get_num_bytes(&byte_cursor), &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != H5_bcursor_get_num_bytes(&byte_cursor))
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != H5_bcursor_get_position(&byte_cursor))
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, BYTE_CURSOR_TEST_COMMON_SIZE, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor) != 0)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE))
        TEST_ERROR;

    if (H5_bcursor_split(&byte_cursor_size_unknown, H5_bcursor_get_num_bytes(&byte_cursor_size_unknown),
                         &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor_size_unknown))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != H5_bcursor_get_num_bytes(&byte_cursor_size_unknown))
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != H5_bcursor_get_position(&byte_cursor_size_unknown))
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, BYTE_CURSOR_TEST_COMMON_SIZE, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor_size_unknown) != 0)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - 1) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_split(&byte_cursor, H5_bcursor_get_num_bytes(&byte_cursor), &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != H5_bcursor_get_num_bytes(&byte_cursor))
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 0)
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor) != BYTE_CURSOR_TEST_COMMON_SIZE - 1)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 1)
        TEST_ERROR;
    if (0 != memcmp(&buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1], ref_buf, 1))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - 1) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_split(&byte_cursor_size_unknown, H5_bcursor_get_num_bytes(&byte_cursor_size_unknown),
                         &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor_size_unknown))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != H5_bcursor_get_num_bytes(&byte_cursor_size_unknown))
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 0)
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor_size_unknown) != BYTE_CURSOR_TEST_COMMON_SIZE - 1)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 1)
        TEST_ERROR;
    if (0 != memcmp(&buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1], ref_buf, 1))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_split(&byte_cursor, 1, &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != 1)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 0)
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor) != 0)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 1)
        TEST_ERROR;
    if (0 != memcmp(buf, ref_buf, 1))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor_size_unknown, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_split(&byte_cursor_size_unknown, 1, &sub_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_buf_ptr(&sub_cursor) != H5_bcursor_get_buf_ptr(&byte_cursor_size_unknown))
        TEST_ERROR;
    if (H5_bcursor_get_num_bytes(&sub_cursor) != 1)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 0)
        TEST_ERROR;

    if (H5_bcursor_read(&sub_cursor, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_get_position(&byte_cursor) != 0)
        TEST_ERROR;
    if (H5_bcursor_get_position(&sub_cursor) != 1)
        TEST_ERROR;
    if (0 != memcmp(buf, ref_buf, 1))
        TEST_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_memcmp(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    uint8_t      ref_buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    int          memcmp_ret = 0;

    TESTING("H5_bcursor_memcmp()");

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        buf[i] = ref_buf[i] = (uint8_t)i;

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_memcmp(&byte_cursor, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE, &memcmp_ret) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp_ret)
        FAIL_STACK_ERROR;

    if (H5_bcursor_memcmp(&byte_cursor_size_unknown, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE, &memcmp_ret) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp_ret)
        FAIL_STACK_ERROR;

    if (H5_bcursor_skip(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE / 2) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_skip(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE / 2) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_memcmp(&byte_cursor, ref_buf + (BYTE_CURSOR_TEST_COMMON_SIZE / 2),
                          H5_bcursor_get_num_bytes(&byte_cursor), &memcmp_ret) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp_ret)
        TEST_ERROR;

    if (H5_bcursor_memcmp(&byte_cursor_size_unknown, ref_buf + (BYTE_CURSOR_TEST_COMMON_SIZE / 2),
                          BYTE_CURSOR_TEST_COMMON_SIZE - (BYTE_CURSOR_TEST_COMMON_SIZE / 2), &memcmp_ret) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp_ret)
        TEST_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_strnlen(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    char         buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    size_t       str_length;

    TESTING("H5_bcursor_strnlen()");

    if (H5_bcursor_init((const uint8_t *)buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown((const uint8_t *)buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    strncpy(buf, "test_string", BYTE_CURSOR_TEST_COMMON_SIZE);
    buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1] = '\0';

    str_length = H5_bcursor_strnlen(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor, SIZE_MAX);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor_size_unknown, SIZE_MAX);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        buf[i] = 'A';

    str_length = H5_bcursor_strnlen(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - 1);
    if (str_length != BYTE_CURSOR_TEST_COMMON_SIZE - 1)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - 1);
    if (str_length != BYTE_CURSOR_TEST_COMMON_SIZE - 1)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    str_length = H5_bcursor_strnlen(&byte_cursor, SIZE_MAX);
    if (str_length > BYTE_CURSOR_TEST_COMMON_SIZE)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_strncpy(void)
{
    H5_bcursor_ret_t ret;
    H5_bcursor_t     byte_cursor;
    H5_bcursor_t     byte_cursor_size_unknown;
    char             buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    char             ref_buf[BYTE_CURSOR_TEST_COMMON_SIZE];

    TESTING("H5_bcursor_strncpy()");

    if (H5_bcursor_init((const uint8_t *)buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown((const uint8_t *)buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    strncpy(buf, "test_string", BYTE_CURSOR_TEST_COMMON_SIZE);
    buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1] = '\0';

    if (H5_bcursor_strncpy(&byte_cursor, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    if (H5_bcursor_strncpy(&byte_cursor_size_unknown, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_strncpy(&byte_cursor, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE + 1);
    }
    H5E_END_TRY
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_strncpy(&byte_cursor, ref_buf, SIZE_MAX);
    }
    H5E_END_TRY
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_strndup(void)
{
    H5_bcursor_ret_t bc_ret;
    H5_bcursor_t     byte_cursor;
    H5_bcursor_t     byte_cursor_size_unknown;
    char             buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    char            *ref_buf = NULL;

    TESTING("H5_bcursor_strndup()");

    if (H5_bcursor_init((const uint8_t *)buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown((const uint8_t *)buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    strncpy(buf, "test_string", BYTE_CURSOR_TEST_COMMON_SIZE);
    buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1] = '\0';

    if (H5_bcursor_strndup(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    if (H5_bcursor_strndup(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    if (H5_bcursor_strndup(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - 1, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    if (H5_bcursor_strndup(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - 1, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    H5E_BEGIN_TRY
    {
        bc_ret = H5_bcursor_strndup(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE + 1, &ref_buf);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != bc_ret) {
        H5MM_free(ref_buf);
        ref_buf = NULL;
        TEST_ERROR;
    }

    if (H5_bcursor_strndup(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE + 1, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    H5E_BEGIN_TRY
    {
        bc_ret = H5_bcursor_strndup(&byte_cursor, SIZE_MAX, &ref_buf);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != bc_ret) {
        H5MM_free(ref_buf);
        ref_buf = NULL;
        TEST_ERROR;
    }

    if (H5_bcursor_strndup(&byte_cursor_size_unknown, SIZE_MAX, &ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != strcmp(buf, ref_buf))
        TEST_ERROR;

    H5MM_free(ref_buf);
    ref_buf = NULL;

    PASSED();

    return SUCCEED;

error:
    H5MM_free(ref_buf);

    return 1;
}

static herr_t
test_H5_bcursor_read(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    uint8_t      ref_buf[BYTE_CURSOR_TEST_COMMON_SIZE] = {0};
    herr_t       ret;

    TESTING("H5_bcursor_read()");

    if (H5_bcursor_init(buf, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        buf[i] = (uint8_t)i;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_read(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE + 1, ref_buf);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_read(&byte_cursor, SIZE_MAX, ref_buf);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    if (H5_bcursor_read(&byte_cursor, 0, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_read(&byte_cursor_size_unknown, 0, ref_buf) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_read(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE))
        TEST_ERROR;

    if (H5_bcursor_read(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_read(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE - 1))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor_size_unknown, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_read(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (0 != memcmp(buf, ref_buf, BYTE_CURSOR_TEST_COMMON_SIZE - 1))
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE - 1) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_read(&byte_cursor, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (ref_buf[0] != buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1])
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE - 1) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_read(&byte_cursor_size_unknown, 1, ref_buf) < 0)
        FAIL_STACK_ERROR;
    if (ref_buf[0] != buf[BYTE_CURSOR_TEST_COMMON_SIZE - 1])
        TEST_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_skip(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    herr_t       ret;

    TESTING("H5_bcursor_skip()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_skip(&byte_cursor, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_skip(&byte_cursor_size_unknown, 0) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_skip(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE + 1);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    if (H5_bcursor_skip(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE + 1) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_skip(&byte_cursor, SIZE_MAX);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        if (H5_bcursor_skip(&byte_cursor, 1) < 0)
            FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        if (H5_bcursor_skip(&byte_cursor_size_unknown, 1) < 0)
            FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_skip(&byte_cursor, 1);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    if (H5_bcursor_skip(&byte_cursor_size_unknown, 1) < 0)
        FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_seek(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint8_t      buf[BYTE_CURSOR_TEST_COMMON_SIZE];
    herr_t       ret;

    TESTING("H5_bcursor_seek()");

    if (H5_bcursor_init(buf, BYTE_CURSOR_TEST_COMMON_SIZE, &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_seek(&byte_cursor, 0) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_seek(&byte_cursor_size_unknown, 0) < 0)
        FAIL_STACK_ERROR;

    if (H5_bcursor_seek(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_seek(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_seek(&byte_cursor, BYTE_CURSOR_TEST_COMMON_SIZE + 1);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    if (H5_bcursor_seek(&byte_cursor_size_unknown, BYTE_CURSOR_TEST_COMMON_SIZE + 1) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_seek(&byte_cursor, SIZE_MAX);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        if (H5_bcursor_seek(&byte_cursor, i) < 0)
            FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_COMMON_SIZE; i++)
        if (H5_bcursor_seek(&byte_cursor_size_unknown, i) < 0)
            FAIL_STACK_ERROR;

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_u16(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint16_t     buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    uint16_t     entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_u16()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (uint16_t)i;
        UINT16ENCODE(buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u16(&byte_cursor, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint16_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u16(&byte_cursor_size_unknown, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint16_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_u16(&byte_cursor, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_u32(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint32_t     buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    uint32_t     entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_u32()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (uint32_t)i;
        UINT32ENCODE(buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u32(&byte_cursor, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint32_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u32(&byte_cursor_size_unknown, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint32_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_u32(&byte_cursor, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_var_u32(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint32_t     buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    uint32_t     entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_var_u32()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (uint32_t)i;
        UINT32ENCODE_VAR(buf_ptr, entry, sizeof(uint32_t));
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_var_u32(&byte_cursor, sizeof(uint32_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint32_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_var_u32(&byte_cursor_size_unknown, sizeof(uint32_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint32_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_var_u32(&byte_cursor, sizeof(uint32_t), &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_u64(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint64_t     buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    uint64_t     entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_u64()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (uint64_t)i;
        UINT64ENCODE(buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u64(&byte_cursor, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint64_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_u64(&byte_cursor_size_unknown, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint64_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_u64(&byte_cursor, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_var_u64(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    uint64_t     buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    uint64_t     entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_var_u64()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (uint64_t)i;
        UINT64ENCODE_VAR(buf_ptr, entry, sizeof(uint64_t));
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_var_u64(&byte_cursor, sizeof(uint64_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint64_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_var_u64(&byte_cursor_size_unknown, sizeof(uint64_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (uint64_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_var_u64(&byte_cursor, sizeof(uint64_t), &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_i32(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    int32_t      buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    int32_t      entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_i32()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (int32_t)i;
        INT32ENCODE(buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_i32(&byte_cursor, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (int32_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_i32(&byte_cursor_size_unknown, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (int32_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_i32(&byte_cursor, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_i64(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    int64_t      buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    int64_t      entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_i64()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (int64_t)i;
        INT64ENCODE(buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_i64(&byte_cursor, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (int64_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_i64(&byte_cursor_size_unknown, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (int64_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_i64(&byte_cursor, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

static herr_t
test_H5_bcursor_decode_file_addr(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    haddr_t      buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    haddr_t      entry;
    uint8_t     *buf_ptr;
    H5F_t       *f = NULL;
    herr_t       ret;

    TESTING("H5_bcursor_decode_file_addr()");

    if (NULL == (f = H5F_fake_alloc(0)))
        FAIL_STACK_ERROR;
    f->shared->sizeof_addr = H5F_OBJ_ADDR_SIZE;

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (haddr_t)i;
        H5F_addr_encode(f, &buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_addr(&byte_cursor, f, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (haddr_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_addr(&byte_cursor_size_unknown, f, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (haddr_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_file_addr(&byte_cursor, f, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    if (H5F_fake_free(f) < 0)
        FAIL_STACK_ERROR;
    f = NULL;

    PASSED();

    return SUCCEED;

error:
    H5F_fake_free(f);

    return 1;
}

static herr_t
test_H5_bcursor_decode_file_addr_len(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    haddr_t      buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    haddr_t      entry;
    uint8_t     *buf_ptr;
    H5F_t       *f = NULL;
    herr_t       ret;

    TESTING("H5_bcursor_decode_file_addr_len()");

    if (NULL == (f = H5F_fake_alloc(0)))
        FAIL_STACK_ERROR;
    f->shared->sizeof_addr = H5F_OBJ_ADDR_SIZE;

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (haddr_t)i;
        H5F_addr_encode_len(H5F_SIZEOF_ADDR(f), &buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_addr_len(&byte_cursor, H5F_SIZEOF_ADDR(f), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (haddr_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_addr_len(&byte_cursor_size_unknown, H5F_SIZEOF_ADDR(f), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (haddr_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_file_addr_len(&byte_cursor, H5F_SIZEOF_ADDR(f), &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    if (H5F_fake_free(f) < 0)
        FAIL_STACK_ERROR;
    f = NULL;

    PASSED();

    return SUCCEED;

error:
    H5F_fake_free(f);

    return 1;
}

static herr_t
test_H5_bcursor_decode_file_hsize(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    hsize_t      buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    hsize_t      entry;
    uint8_t     *buf_ptr;
    H5F_t       *f = NULL;
    herr_t       ret;

    TESTING("H5_bcursor_decode_file_hsize()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    if (NULL == (f = H5F_fake_alloc(3)))
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_file_hsize(&byte_cursor, f, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_file_hsize(&byte_cursor_size_unknown, f, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    if (H5F_fake_free(f) < 0)
        FAIL_STACK_ERROR;
    f = NULL;

    if (NULL == (f = H5F_fake_alloc(0)))
        FAIL_STACK_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (hsize_t)i;
        H5F_ENCODE_LENGTH(f, buf_ptr, entry);
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_hsize(&byte_cursor, f, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (hsize_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_file_hsize(&byte_cursor_size_unknown, f, &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (hsize_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_file_hsize(&byte_cursor, f, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    if (H5F_fake_free(f) < 0)
        FAIL_STACK_ERROR;
    f = NULL;

    PASSED();

    return SUCCEED;

error:
    H5F_fake_free(f);

    return 1;
}

static herr_t
test_H5_bcursor_decode_len(void)
{
    H5_bcursor_t byte_cursor;
    H5_bcursor_t byte_cursor_size_unknown;
    size_t       buf[BYTE_CURSOR_TEST_ENC_DEC_NELEM];
    size_t       entry;
    uint8_t     *buf_ptr;
    herr_t       ret;

    TESTING("H5_bcursor_decode_len()");

    buf_ptr = (uint8_t *)buf;
    if (H5_bcursor_init(buf_ptr, sizeof(buf), &byte_cursor) < 0)
        FAIL_STACK_ERROR;
    if (H5_bcursor_init_size_unknown(buf_ptr, &byte_cursor_size_unknown) < 0)
        FAIL_STACK_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_len(&byte_cursor, 3, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_len(&byte_cursor_size_unknown, 3, &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_BADARGS != ret)
        TEST_ERROR;

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        entry = (size_t)i;
        H5_ENCODE_LENGTH_LEN(buf_ptr, entry, sizeof(size_t));
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_len(&byte_cursor, sizeof(size_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (size_t)i)
            TEST_ERROR;
    }

    for (size_t i = 0; i < BYTE_CURSOR_TEST_ENC_DEC_NELEM; i++) {
        if (H5_bcursor_decode_len(&byte_cursor_size_unknown, sizeof(size_t), &entry) < 0)
            FAIL_STACK_ERROR;
        if (entry != (size_t)i)
            TEST_ERROR;
    }

    H5E_BEGIN_TRY
    {
        ret = H5_bcursor_decode_len(&byte_cursor, sizeof(size_t), &entry);
    }
    H5E_END_TRY;
    if (H5_BCURSOR_OVERFLOW != ret)
        TEST_ERROR;

    /* Above skipped for byte cursor of unknown size */

    PASSED();

    return SUCCEED;

error:
    return 1;
}

int
main(int argc, char **argv)
{
    int nerrors = 0;

    HDcompile_assert(BYTE_CURSOR_TEST_COMMON_SIZE > 0);

    (void)argc;
    (void)argv;
    h5_test_init();

    nerrors += test_H5_bcursor_init();
    nerrors += test_H5_bcursor_init_size_unknown();
    nerrors += test_H5_bcursor_get_buf_ptr();
    nerrors += test_H5_bcursor_get_num_bytes();
    nerrors += test_H5_bcursor_get_position();
    nerrors += test_H5_bcursor_has_num_bytes();
    nerrors += test_H5_bcursor_split();
    nerrors += test_H5_bcursor_memcmp();
    nerrors += test_H5_bcursor_strnlen();
    nerrors += test_H5_bcursor_strncpy();
    nerrors += test_H5_bcursor_strndup();
    nerrors += test_H5_bcursor_read();
    nerrors += test_H5_bcursor_skip();
    nerrors += test_H5_bcursor_seek();
    nerrors += test_H5_bcursor_decode_u16();
    nerrors += test_H5_bcursor_decode_u32();
    nerrors += test_H5_bcursor_decode_var_u32();
    nerrors += test_H5_bcursor_decode_u64();
    nerrors += test_H5_bcursor_decode_var_u64();
    nerrors += test_H5_bcursor_decode_i32();
    nerrors += test_H5_bcursor_decode_i64();
    nerrors += test_H5_bcursor_decode_file_addr();
    nerrors += test_H5_bcursor_decode_file_addr_len();
    nerrors += test_H5_bcursor_decode_file_hsize();
    nerrors += test_H5_bcursor_decode_len();

    if (nerrors) {
        printf("***** %d FAILURE%s! *****\n", nerrors, 1 == nerrors ? "" : "S");
        goto error;
    }

    printf("All byte cursor tests passed.\n");

    return EXIT_SUCCESS;

error:
    return EXIT_FAILURE;
}

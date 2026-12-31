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
 * Purpose:	Test plugin for the filter_plugin.c test, with a filter class
 *		version that this library does not know.
 */

#include <stddef.h>

#include "H5PLextern.h"

#define FILTER5_ID 261

static size_t
filter_noop(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values, size_t nbytes,
            size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;

    return nbytes;
}

/* Filter class struct */
const H5Z_class2_t FILTER_INFO[1] = {{
    H5Z_CLASS_T_VERS_4 + 1, /* A version newer than any in this library */
    FILTER5_ID,             /* Filter ID number                         */
    1,                      /* Encoding enabled                         */
    1,                      /* Decoding enabled                         */
    "test filter plugin 5", /* Filter name                              */
    NULL,                   /* The "can apply" callback                 */
    NULL,                   /* The "set local" callback                 */
    filter_noop,            /* The actual filter function               */
}};

H5PL_type_t
H5PLget_plugin_type(void)
{
    return H5PL_TYPE_FILTER;
}
const void *
H5PLget_plugin_info(void)
{
    return FILTER_INFO;
}

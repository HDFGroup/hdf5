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
 * Purpose:    Tests h5repack's "-f UD=<id>,<flags>,<key>=<value>,..." string-based
 *             filter configuration form.  This is an H5Z_class4_t plugin
 *             whose set_config parses mode="rate",rate=<N> into cd_values, and
 *             whose get_config reconstructs the same string for h5dump -p's
 *             PARAMS_STRING output.
 */

#include <stdint.h>
#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include "H5PLextern.h"

#define H5Z_FILTER_DYNLIB3 261

static size_t H5Z_filter_dynlib3(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                                 const H5Z_filter_ctx_t *ctx, hid_t dxpl_id, size_t ndims,
                                 const hsize_t *scaled, size_t nbytes, size_t *buf_size, void **buf);
static herr_t H5Z_dynlib3_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts,
                                     unsigned cd_values[], size_t cd_values_size);
static herr_t H5Z_dynlib3_get_config(unsigned flags, size_t cd_nelmts, const unsigned cd_values[], char *buf,
                                     size_t *buf_size);

/* This message derives from H5Z */
static const H5Z_class4_t H5Z_DYNLIB3[1] = {{
    H5Z_CLASS_T_VERS_4,                                        /* H5Z_class4_t version */
    H5Z_FILTER_DYNLIB3,                                        /* Filter id number               */
    1, 1,                                                      /* Encoding and decoding enabled  */
    "dynlib3",                                                 /* Filter name for debugging      */
    NULL,                                                      /* The "can apply" callback       */
    NULL,                                                      /* The "set local" callback       */
    H5Z_filter_dynlib3,                                        /* The actual filter function     */
    0,                                                         /* feature_flags */
    H5Z_dynlib3_set_config,                                    /* String configuration setter    */
    H5Z_dynlib3_get_config,                                    /* String configuration getter    */
    "Test filter with string-based configuration (mode=rate)", /* Description                   */
}};

H5PL_type_t
H5PLget_plugin_type(void)
{
    return H5PL_TYPE_FILTER;
}
const void *
H5PLget_plugin_info(void)
{
    return H5Z_DYNLIB3;
}

/*-------------------------------------------------------------------------
 * Function:    H5Z_dynlib3_set_config
 *
 * Purpose:     Stores the "rate" of mode="rate",rate=<float> in two
 *              cd_values, the low and then the high 32 bits of the double.
 *              No precision is lost, and the split does not depend on the
 *              byte order of the machine.
 *
 * Return:      Success:    0
 *              Failure:    -1
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z_dynlib3_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts, unsigned cd_values[],
                       size_t cd_values_size)
{
    double   rate = 0.0;
    uint64_t bits;

    (void)flags;

    *cd_nelmts = 2;

    /* Size-query pass: report how many cd_values slots are needed. */
    if (cd_values == NULL)
        return 0;

    if (cd_values_size < 2)
        return -1;

    if (H5Zconfig_get_double(config, "rate", &rate) <= 0)
        return -1;

    memcpy(&bits, &rate, sizeof(bits));
    cd_values[0] = (unsigned)(bits & 0xffffffffU);
    cd_values[1] = (unsigned)(bits >> 32);

    return 0;
} /* end H5Z_dynlib3_set_config() */

/*-------------------------------------------------------------------------
 * Function:    H5Z_dynlib3_get_config
 *
 * Purpose:     Rebuilds mode="rate",rate=<float> from the two cd_values.
 *              17 significant digits are enough to read back the same double.
 *
 * Return:      Success:    0
 *              Failure:    -1
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z_dynlib3_get_config(unsigned flags, size_t cd_nelmts, const unsigned cd_values[], char *buf,
                       size_t *buf_size)
{
    double   rate;
    uint64_t bits;
    char     tmp[64];
    int      len;

    (void)flags;

    if (cd_nelmts != 2)
        return -1;

    bits = ((uint64_t)cd_values[1] << 32) | cd_values[0];
    memcpy(&rate, &bits, sizeof(rate));

    if ((len = snprintf(tmp, sizeof(tmp), "mode=\"rate\",rate=%.16e", rate)) < 0 ||
        (size_t)len >= sizeof(tmp))
        return -1;

    if (buf) {
        if (*buf_size <= (size_t)len)
            return -1;
        memcpy(buf, tmp, (size_t)len + 1);
    }
    *buf_size = (size_t)len;

    return 0;
} /* end H5Z_dynlib3_get_config() */

/*-------------------------------------------------------------------------
 * Function:    H5Z_filter_dynlib3
 *
 * Purpose:     Identity filter -- this plugin exists to exercise the
 *              string-based configuration path, not data transformation.
 *
 * Return:      Success:    Data chunk size (unchanged)
 *-------------------------------------------------------------------------
 */
static size_t
H5Z_filter_dynlib3(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                   const H5Z_filter_ctx_t *ctx, hid_t dxpl_id, size_t ndims, const hsize_t *scaled,
                   size_t nbytes, size_t *buf_size, void **buf)
{
    (void)flags;
    (void)ctx;
    (void)cd_nelmts;
    (void)cd_values;
    (void)dxpl_id;
    (void)scaled;
    (void)ndims;
    (void)buf_size;
    (void)buf;

    return nbytes;
} /* end H5Z_filter_dynlib3() */

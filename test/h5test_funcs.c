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
 * Purpose: General tests for the functions in the h5test testing framework
 */

#include "h5test.h"

#define FILE_NAME "h5test_tests"

static int
test_h5_using_native_vol(void)
{
    H5VL_class_t *vol_cls = NULL;
    hid_t         file_id = H5I_INVALID_HID;
    hid_t         fapl_id = H5I_INVALID_HID;
    hid_t         vol_id  = H5I_INVALID_HID;
    bool          is_native;
    char          filename[256];
    herr_t        ret;

    TESTING("h5_using_native_vol()");

    h5_fixname(FILE_NAME, H5P_DEFAULT, filename, sizeof(filename));
    if ((file_id = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT)) < 0)
        TEST_ERROR;

    /* At least one of the fapl_id / obj_id arguments must be valid */
    H5E_BEGIN_TRY
    {
        ret = h5_using_native_vol(H5I_INVALID_HID, H5I_INVALID_HID, &is_native);
    }
    H5E_END_TRY;
    if (ret >= 0)
        TEST_ERROR;

    /* fapl_id should be ignored when a valid object ID is given */
    if (h5_using_native_vol(H5I_INVALID_HID, file_id, &is_native) < 0)
        TEST_ERROR;
    if (!is_native)
        TEST_ERROR;

    /* fapl_id should be used when an invalid object ID is given.
     * H5P_DEFAULT should be translated to H5P_FILE_ACCESS_DEFAULT
     */
    if (h5_using_native_vol(H5P_DEFAULT, H5I_INVALID_HID, &is_native) < 0)
        TEST_ERROR;
    if (!is_native)
        TEST_ERROR;

    /* Check a non-native VOL */
    vol_cls = h5_get_dummy_vol_class();
    if ((vol_id = H5VLregister_connector(vol_cls, H5P_DEFAULT)) < 0)
        TEST_ERROR;

    if ((fapl_id = H5Pcreate(H5P_FILE_ACCESS)) < 0)
        TEST_ERROR;
    if (H5Pset_vol(fapl_id, vol_id, NULL) < 0)
        TEST_ERROR;
    if (h5_using_native_vol(fapl_id, H5I_INVALID_HID, &is_native) < 0)
        TEST_ERROR;
    if (is_native)
        TEST_ERROR;
    if (H5Pclose(fapl_id) < 0)
        TEST_ERROR;
    if (H5VLunregister_connector(vol_id) < 0)
        TEST_ERROR;

    free(vol_cls);
    vol_cls = NULL;

    if (H5Fclose(file_id) < 0)
        TEST_ERROR;

    if (H5Fdelete(filename, H5P_DEFAULT) < 0)
        TEST_ERROR;

    PASSED();

    return 0;

error:
    free(vol_cls);

    H5E_BEGIN_TRY
    {
        H5VLunregister_connector(vol_id);
        H5Pclose(fapl_id);
        H5Fclose(file_id);
        H5Fdelete(filename, H5P_DEFAULT);
    }
    H5E_END_TRY;

    return -1;
}

int
main(void)
{
    int nerrors = 0;

    h5_test_init();

    puts("Testing h5test framework functions");

    nerrors += test_h5_using_native_vol() < 0 ? 1 : 0;

    if (nerrors) {
        printf("***** %d h5test test%s FAILED! *****\n", nerrors, nerrors > 1 ? "S" : "");
        exit(EXIT_FAILURE);
    }

    puts("All h5test tests passed.");

    exit(EXIT_SUCCESS);
}

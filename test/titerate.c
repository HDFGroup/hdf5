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

/***********************************************************
 *
 * Test program:     titerate
 *
 * Test the Group & Attribute functionality
 *
 *************************************************************/

#include "testhdf5.h"
#include "H5srcdir.h"

#define DATAFILE "titerate.h5"

/* Number of datasets for group iteration test */
#define NDATASETS 50

/* Number of attributes for attribute iteration test */
#define NATTR 50

/* Number of groups for second group iteration test */
#define ITER_NGROUPS 150

/* General maximum length of names used */
#define NAMELEN 80

/* 1-D dataset with fixed dimensions */
#define SPACE1_RANK 1
#define SPACE1_DIM1 4

/* Used by test_reference_obj() and test_reference_attr() */
#define NON_NULL_BUF "NON_NULL_BUF"

typedef enum { RET_ZERO, RET_TWO, RET_CHANGE, RET_CHANGE2 } iter_enum;

/* Custom group iteration callback data */
typedef struct {
    char       name[NAMELEN]; /* The name of the object */
    H5O_type_t type;          /* The type of the object */
    iter_enum  command;       /* The type of return value */
} iter_info;

/* Definition for test_corrupted_attnamelen */
#define CORRUPTED_ATNAMELEN_FILE "memleak_H5O_dtype_decode_helper_H5Odtype.h5"
#define DSET_NAME                "image"
typedef struct searched_err_t {
    char message[256];
    bool found;
} searched_err_t;

/* Call back function for test_corrupted_attnamelen */
static int find_err_msg_cb(unsigned n, const H5E_error2_t *err_desc, void *_client_data);

/* Local functions */
int           iter_strcmp(const void *s1, const void *s2);
int           iter_strcmp2(const void *s1, const void *s2);
static herr_t liter_cb(hid_t group, const char *name, const H5L_info2_t *info, void *op_data);
static herr_t liter_cb2(hid_t group, const char *name, const H5L_info2_t *info, void *op_data);
herr_t        aiter_cb(hid_t group, const char *name, const H5A_info_t *ainfo, void *op_data);

/****************************************************************
**
**  iter_strcmp(): String comparison routine for qsort
**
****************************************************************/
H5_ATTR_PURE int
iter_strcmp(const void *s1, const void *s2)
{
    return (strcmp(*(const char *const *)s1, *(const char *const *)s2));
}

/****************************************************************
**
**  liter_cb(): Custom link iteration callback routine.
**
****************************************************************/
static herr_t
liter_cb(hid_t H5_ATTR_UNUSED group, const char *name, const H5L_info2_t H5_ATTR_UNUSED *link_info,
         void *op_data)
{
    iter_info *info   = (iter_info *)op_data;
    static int count  = 0;
    static int count2 = 0;

    if (!(vol_cap_flags_g & H5VL_CAP_FLAG_ITERATE)) {
        SKIPPED();
        printf("    API functions for iterate aren't "
               "supported with this connector\n");
        return 1;
    }

    strcpy(info->name, name);

    switch (info->command) {
        case RET_ZERO:
            return (0);

        case RET_TWO:
            return (2);

        case RET_CHANGE:
            count++;
            return (count > 10 ? 1 : 0);

        case RET_CHANGE2:
            count2++;
            return (count2 > 10 ? 1 : 0);

        default:
            printf("invalid iteration command");
            return (-1);
    } /* end switch */
} /* end liter_cb() */

/****************************************************************
**
**  test_iter_group(): Test group iteration functionality
**
****************************************************************/
static void
test_iter_group(hid_t fapl, bool new_format)
{
    hid_t      file;                  /* File ID */
    hid_t      dataset;               /* Dataset ID */
    hid_t      datatype;              /* Common datatype ID */
    hid_t      filespace;             /* Common dataspace ID */
    hid_t      root_group, grp;       /* Root group ID */
    int        i;                     /* counting variable */
    hsize_t    idx;                   /* Index in the group */
    char       name[NAMELEN];         /* temporary name buffer */
    char      *lnames[NDATASETS + 2]; /* Names of the links created */
    char       dataset_name[NAMELEN]; /* dataset name */
    iter_info  info;                  /* Custom iteration information */
    H5G_info_t ginfo;                 /* Buffer for querying object's info */
    herr_t     ret;                   /* Generic return value */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Group Iteration Functionality\n"));

    if (!(vol_cap_flags_g & H5VL_CAP_FLAG_FILE_BASIC) || !(vol_cap_flags_g & H5VL_CAP_FLAG_GROUP_BASIC) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_GROUP_MORE) || !(vol_cap_flags_g & H5VL_CAP_FLAG_DATASET_BASIC) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_STORED_DATATYPES) || !(vol_cap_flags_g & H5VL_CAP_FLAG_LINK_MORE) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_ITERATE)) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    /* Create the test file with the datasets */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    /* Test iterating over empty group */
    info.command = RET_ZERO;
    idx          = 0;
    ret          = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    VERIFY(ret, SUCCEED, "H5Literate2");

    datatype = H5Tcopy(H5T_NATIVE_INT);
    CHECK(datatype, FAIL, "H5Tcopy");

    filespace = H5Screate(H5S_SCALAR);
    CHECK(filespace, FAIL, "H5Screate");

    for (i = 0; i < NDATASETS; i++) {
        snprintf(name, sizeof(name), "Dataset %d", i);
        dataset = H5Dcreate2(file, name, datatype, filespace, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
        CHECK(dataset, FAIL, "H5Dcreate2");

        /* Keep a copy of the dataset names around for later */
        lnames[i] = strdup(name);
        CHECK_PTR(lnames[i], "strdup");

        ret = H5Dclose(dataset);
        CHECK(ret, FAIL, "H5Dclose");
    } /* end for */

    /* Create a group and named datatype under root group for testing */
    grp = H5Gcreate2(file, "grp", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Gcreate2");

    lnames[NDATASETS] = strdup("grp");
    CHECK_PTR(lnames[NDATASETS], "strdup");

    ret = H5Tcommit2(file, "dtype", datatype, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Tcommit2");

    lnames[NDATASETS + 1] = strdup("dtype");
    CHECK_PTR(lnames[NDATASETS], "strdup");

    /* Close everything up */
    ret = H5Tclose(datatype);
    CHECK(ret, FAIL, "H5Tclose");

    ret = H5Gclose(grp);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Sclose(filespace);
    CHECK(ret, FAIL, "H5Sclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Sort the dataset names */
    qsort(lnames, (size_t)(NDATASETS + 2), sizeof(char *), iter_strcmp);

    /* Iterate through the datasets in the root group in various ways */
    file = H5Fopen(DATAFILE, H5F_ACC_RDONLY, fapl);
    CHECK(file, FAIL, "H5Fopen");

    /* These two functions, H5Oget_info_by_idx and H5Lget_name_by_idx, actually
     * iterate through B-tree for group members in internal library design.
     */
    root_group = H5Gopen2(file, "/", H5P_DEFAULT);
    CHECK(root_group, FAIL, "H5Gopen2");

    ret = H5Gget_info(root_group, &ginfo);
    CHECK(ret, FAIL, "H5Gget_info");
    VERIFY(ginfo.nlinks, (NDATASETS + 2), "H5Gget_info");

    for (i = 0; i < (int)ginfo.nlinks; i++) {
        H5O_info2_t oinfo; /* Object info */

        ret = (herr_t)H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i,
                                         dataset_name, (size_t)NAMELEN, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_name_by_idx");

        //! [H5Oget_info_by_idx3_snip]

        ret = H5Oget_info_by_idx3(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &oinfo,
                                  H5O_INFO_BASIC, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Oget_info_by_idx");

        //! [H5Oget_info_by_idx3_snip]

    } /* end for */

    H5E_BEGIN_TRY
    {
        ret =
            (herr_t)H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)(NDATASETS + 3),
                                       dataset_name, (size_t)NAMELEN, H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Lget_name_by_idx");

    ret = H5Gclose(root_group);
    CHECK(ret, FAIL, "H5Gclose");

    /* These two functions, H5Oget_info_by_idx and H5Lget_name_by_idx, actually
     * iterate through B-tree for group members in internal library design.
     *  (Same as test above, but with the file ID instead of opening the root group)
     */
    ret = H5Gget_info(file, &ginfo);
    CHECK(ret, FAIL, "H5Gget_info");
    VERIFY(ginfo.nlinks, NDATASETS + 2, "H5Gget_info");

    for (i = 0; i < (int)ginfo.nlinks; i++) {
        H5O_info2_t oinfo; /* Object info */

        ret = (herr_t)H5Lget_name_by_idx(file, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, dataset_name,
                                         (size_t)NAMELEN, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_name_by_idx");

        ret = H5Oget_info_by_idx3(file, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &oinfo, H5O_INFO_BASIC,
                                  H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Oget_info_by_idx3");
    } /* end for */

    H5E_BEGIN_TRY
    {
        ret = (herr_t)H5Lget_name_by_idx(file, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)(NDATASETS + 3),
                                         dataset_name, (size_t)NAMELEN, H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Lget_name_by_idx");

    /* Test invalid indices for starting iteration */
    info.command = RET_ZERO;
    idx          = (hsize_t)-1;
    H5E_BEGIN_TRY
    {
        ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Literate2");

    /* Test skipping exactly as many entries as in the group */
    idx = NDATASETS + 2;
    H5E_BEGIN_TRY
    {
        ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Literate2");

    /* Test skipping more entries than are in the group */
    idx = NDATASETS + 3;
    H5E_BEGIN_TRY
    {
        ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Literate2");

    /* Test all objects in group, when callback always returns 0 */
    info.command = RET_ZERO;
    idx          = 0;
    if ((ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info)) > 0)
        TestErrPrintf("Group iteration function didn't return zero correctly!\n");

    /* Test all objects in group, when callback always returns 1 */
    /* This also tests the "restarting" ability, because the index changes */
    info.command = RET_TWO;
    i            = 0;
    idx          = 0;
    memset(info.name, 0, NAMELEN);
    H5E_BEGIN_TRY
    {
        ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    }
    H5E_END_TRY
    while (ret > 0) {
        /* Verify return value from iterator gets propagated correctly */
        VERIFY(ret, 2, "H5Literate2");

        /* Increment the number of times "2" is returned */
        i++;

        /* Verify that the index is the correct value */
        VERIFY(idx, (hsize_t)i, "H5Literate2");
        if (idx != (hsize_t)i)
            break;
        if (idx > (NDATASETS + 2))
            TestErrPrintf("Group iteration function walked too far!\n");

        /* Verify that the correct name is retrieved */
        if (strncmp(info.name, lnames[(size_t)(idx - 1)], NAMELEN) != 0)
            TestErrPrintf(
                "Group iteration function didn't return name correctly for link - lnames[%u] = '%s'!\n",
                (unsigned)(idx - 1), lnames[(size_t)(idx - 1)]);

        H5E_BEGIN_TRY
        {
            ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
        }
        H5E_END_TRY
    }
    VERIFY(ret, -1, "H5Literate2");

    if (i != (NDATASETS + 2))
        TestErrPrintf("%u: Group iteration function didn't perform multiple iterations correctly!\n",
                      __LINE__);

    /* Test all objects in group, when callback changes return value */
    /* This also tests the "restarting" ability, because the index changes */
    info.command = new_format ? RET_CHANGE2 : RET_CHANGE;
    i            = 0;
    idx          = 0;
    memset(info.name, 0, NAMELEN);
    H5E_BEGIN_TRY
    {
        ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
    }
    H5E_END_TRY
    while (ret >= 0) {
        /* Verify return value from iterator gets propagated correctly */
        VERIFY(ret, 1, "H5Literate2");

        /* Increment the number of times "1" is returned */
        i++;

        /* Verify that the index is the correct value */
        VERIFY(idx, (hsize_t)(i + 10), "H5Literate2");
        if (idx != (hsize_t)(i + 10))
            break;
        if (idx > (NDATASETS + 2))
            TestErrPrintf("Group iteration function walked too far!\n");

        /* Verify that the correct name is retrieved */
        if (strncmp(info.name, lnames[(size_t)(idx - 1)], NAMELEN) != 0)
            TestErrPrintf(
                "Group iteration function didn't return name correctly for link - lnames[%u] = '%s'!\n",
                (unsigned)(idx - 1), lnames[(size_t)(idx - 1)]);

        H5E_BEGIN_TRY
        {
            ret = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb, &info);
        }
        H5E_END_TRY
    } /* end while */
    VERIFY(ret, -1, "H5Literate2");

    if (i != 42 || idx != 52)
        TestErrPrintf("%u: Group iteration function didn't perform multiple iterations correctly!\n",
                      __LINE__);

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Free the dataset names */
    for (i = 0; i < (NDATASETS + 2); i++)
        free(lnames[i]);
} /* test_iter_group() */

/****************************************************************
**
**  aiter_cb(): Custom group iteration callback routine.
**
****************************************************************/
herr_t
aiter_cb(hid_t H5_ATTR_UNUSED group, const char *name, const H5A_info_t H5_ATTR_UNUSED *ainfo, void *op_data)
{
    iter_info *info   = (iter_info *)op_data;
    static int count  = 0;
    static int count2 = 0;

    strcpy(info->name, name);

    switch (info->command) {
        case RET_ZERO:
            return (0);

        case RET_TWO:
            return (2);

        case RET_CHANGE:
            count++;
            return (count > 10 ? 1 : 0);

        case RET_CHANGE2:
            count2++;
            return (count2 > 10 ? 1 : 0);

        default:
            printf("invalid iteration command");
            return (-1);
    } /* end switch */
} /* end aiter_cb() */

/****************************************************************
**
**  test_iter_attr(): Test attribute iteration functionality
**
****************************************************************/
static void
test_iter_attr(hid_t fapl, bool new_format)
{
    hid_t     file;          /* File ID */
    hid_t     dataset;       /* Common Dataset ID */
    hid_t     filespace;     /* Common dataspace ID */
    hid_t     attribute;     /* Attribute ID */
    int       i;             /* counting variable */
    hsize_t   idx;           /* Index in the attribute list */
    char      name[NAMELEN]; /* temporary name buffer */
    char     *anames[NATTR]; /* Names of the attributes created */
    iter_info info;          /* Custom iteration information */
    herr_t    ret;           /* Generic return value        */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Attribute Iteration Functionality\n"));

    if (!(vol_cap_flags_g & H5VL_CAP_FLAG_FILE_BASIC) || !(vol_cap_flags_g & H5VL_CAP_FLAG_DATASET_BASIC) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_ATTR_BASIC) || !(vol_cap_flags_g & H5VL_CAP_FLAG_ITERATE)) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    memset(&info, 0, sizeof(iter_info));

    /* Create the test file with the datasets */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    filespace = H5Screate(H5S_SCALAR);
    CHECK(filespace, FAIL, "H5Screate");

    dataset = H5Dcreate2(file, "Dataset", H5T_NATIVE_INT, filespace, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(dataset, FAIL, "H5Dcreate2");

    for (i = 0; i < NATTR; i++) {
        snprintf(name, sizeof(name), "Attribute %02d", i);
        attribute = H5Acreate2(dataset, name, H5T_NATIVE_INT, filespace, H5P_DEFAULT, H5P_DEFAULT);
        CHECK(attribute, FAIL, "H5Acreate2");

        /* Keep a copy of the attribute names around for later */
        anames[i] = strdup(name);
        CHECK_PTR(anames[i], "strdup");

        ret = H5Aclose(attribute);
        CHECK(ret, FAIL, "H5Aclose");
    } /* end for */

    /* Close everything up */
    ret = H5Dclose(dataset);
    CHECK(ret, FAIL, "H5Dclose");

    ret = H5Sclose(filespace);
    CHECK(ret, FAIL, "H5Sclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Iterate through the attributes on the dataset in various ways */
    file = H5Fopen(DATAFILE, H5F_ACC_RDONLY, fapl);
    CHECK(file, FAIL, "H5Fopen");

    dataset = H5Dopen2(file, "Dataset", H5P_DEFAULT);
    CHECK(dataset, FAIL, "H5Dopen2");

    /* Test invalid indices for starting iteration */
    info.command = RET_ZERO;

    /* Test skipping exactly as many attributes as there are */
    idx = NATTR;
    H5E_BEGIN_TRY
    {
        ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, aiter_cb, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Aiterate2");

    /* Test skipping more attributes than there are */
    idx = NATTR + 1;
    H5E_BEGIN_TRY
    {
        ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, aiter_cb, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Aiterate2");

    /* Test passing null pointer for callback */
    H5E_BEGIN_TRY
    {
        ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, NULL, &info);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Aiterate2");

    /* Test all attributes on dataset, when callback always returns 0 */
    info.command = RET_ZERO;
    idx          = 0;
    if ((ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, aiter_cb, &info)) > 0)
        TestErrPrintf("Attribute iteration function didn't return zero correctly!\n");

    /* Test all attributes on dataset, when callback always returns 2 */
    /* This also tests the "restarting" ability, because the index changes */
    info.command = RET_TWO;
    i            = 0;
    idx          = 0;
    while ((ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, aiter_cb, &info)) > 0) {
        /* Verify return value from iterator gets propagated correctly */
        VERIFY(ret, 2, "H5Aiterate2");

        /* Increment the number of times "2" is returned */
        i++;

        /* Verify that the index is the correct value */
        VERIFY(idx, (unsigned)i, "H5Aiterate2");

        /* Don't check name when new format is used */
        if (!new_format) {
            /* Verify that the correct name is retrieved */
            if (idx > 0) {
                if (strcmp(info.name, anames[(size_t)idx - 1]) != 0)
                    TestErrPrintf("%u: Attribute iteration function didn't set names correctly, info.name = "
                                  "'%s', anames[%u] = '%s'!\n",
                                  __LINE__, info.name, (unsigned)(idx - 1), anames[(size_t)idx - 1]);
            }
            else
                TestErrPrintf("%u: 'idx' was not set correctly!\n", __LINE__);
        } /* end if */
    }     /* end while */
    VERIFY(ret, -1, "H5Aiterate2");
    if (i != 50 || idx != 50)
        TestErrPrintf("%u: Attribute iteration function didn't perform multiple iterations correctly!\n",
                      __LINE__);

    /* Test all attributes on dataset, when callback changes return value */
    /* This also tests the "restarting" ability, because the index changes */
    info.command = new_format ? RET_CHANGE2 : RET_CHANGE;
    i            = 0;
    idx          = 0;
    while ((ret = H5Aiterate2(dataset, H5_INDEX_NAME, H5_ITER_INC, &idx, aiter_cb, &info)) > 0) {
        /* Verify return value from iterator gets propagated correctly */
        VERIFY(ret, 1, "H5Aiterate2");

        /* Increment the number of times "1" is returned */
        i++;

        /* Verify that the index is the correct value */
        VERIFY(idx, (unsigned)i + 10, "H5Aiterate2");

        /* Don't check name when new format is used */
        if (!new_format) {
            /* Verify that the correct name is retrieved */
            if (idx > 0) {
                if (strcmp(info.name, anames[(size_t)idx - 1]) != 0)
                    TestErrPrintf("%u: Attribute iteration function didn't set names correctly, info.name = "
                                  "'%s', anames[%u] = '%s'!\n",
                                  __LINE__, info.name, (unsigned)(idx - 1), anames[(size_t)idx - 1]);
            }
            else
                TestErrPrintf("%u: 'idx' was not set correctly!\n", __LINE__);
        } /* end if */
    }     /* end while */
    VERIFY(ret, -1, "H5Aiterate2");
    if (i != 40 || idx != 50)
        TestErrPrintf("%u: Attribute iteration function didn't perform multiple iterations correctly!\n",
                      __LINE__);

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    ret = H5Dclose(dataset);
    CHECK(ret, FAIL, "H5Dclose");

    /* Free the attribute names */
    for (i = 0; i < NATTR; i++)
        free(anames[i]);

} /* test_iter_attr() */

/****************************************************************
**
**  iter_strcmp2(): String comparison routine for qsort
**
****************************************************************/
H5_ATTR_PURE int
iter_strcmp2(const void *s1, const void *s2)
{
    return (strcmp((const char *)s1, (const char *)s2));
} /* end iter_strcmp2() */

/****************************************************************
**
**  liter_cb2(): Custom link iteration callback routine.
**
****************************************************************/
static herr_t
liter_cb2(hid_t loc_id, const char *name, const H5L_info2_t H5_ATTR_UNUSED *link_info, void *opdata)
{
    const iter_info *test_info = (const iter_info *)opdata;
    H5O_info2_t      oinfo;
    herr_t           ret; /* Generic return value        */

    if (!(vol_cap_flags_g & H5VL_CAP_FLAG_ITERATE) || !(vol_cap_flags_g & H5VL_CAP_FLAG_LINK_BASIC)) {
        SKIPPED();
        printf("    API functions for iterate and basic links aren't "
               "supported with this connector\n");
        return 1;
    }

    if (strcmp(name, test_info->name) != 0) {
        TestErrPrintf("name = '%s', test_info = '%s'\n", name, test_info->name);
        return (H5_ITER_ERROR);
    } /* end if */

    /*
     * Get type of the object and check it.
     */
    ret = H5Oget_info_by_name3(loc_id, name, &oinfo, H5O_INFO_BASIC, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Oget_info_by_name3");

    if (test_info->type != oinfo.type) {
        TestErrPrintf("test_info->type = %d, oinfo.type = %d\n", test_info->type, (int)oinfo.type);
        return (H5_ITER_ERROR);
    } /* end if */

    return (H5_ITER_STOP);
} /* liter_cb2() */

/****************************************************************
**
**  test_iter_group_large(): Test group iteration functionality
**          for groups with large #'s of objects
**
****************************************************************/
static void
test_iter_group_large(hid_t fapl)
{
    hid_t      file;    /* HDF5 File IDs        */
    hid_t      dataset; /* Dataset ID            */
    hid_t      group;   /* Group ID             */
    hid_t      sid;     /* Dataspace ID            */
    hid_t      tid;     /* Datatype ID            */
    hsize_t    dims[] = {SPACE1_DIM1};
    herr_t     ret;       /* Generic return value        */
    char       gname[20]; /* Temporary group name */
    iter_info *names;     /* Names of objects in the root group */
    iter_info *curr_name; /* Pointer to the current name in the root group */
    int        i;

    /* Compound datatype */
    typedef struct s1_t {
        unsigned int a;
        unsigned int b;
        float        c;
    } s1_t;

    /* Allocate & initialize array */
    names = (iter_info *)calloc((ITER_NGROUPS + 2), sizeof(iter_info));
    CHECK_PTR(names, "calloc");

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Large Group Iteration Functionality\n"));

    if (!(vol_cap_flags_g & H5VL_CAP_FLAG_FILE_BASIC) || !(vol_cap_flags_g & H5VL_CAP_FLAG_GROUP_BASIC) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_DATASET_BASIC) ||
        !(vol_cap_flags_g & H5VL_CAP_FLAG_STORED_DATATYPES) || !(vol_cap_flags_g & H5VL_CAP_FLAG_ITERATE)) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    /* Create file */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    /* Create dataspace for datasets */
    sid = H5Screate_simple(SPACE1_RANK, dims, NULL);
    CHECK(sid, FAIL, "H5Screate_simple");

    /* Create a bunch of groups */
    for (i = 0; i < ITER_NGROUPS; i++) {
        snprintf(gname, sizeof(gname), "Group_%d", i);

        /* Add the name to the list of objects in the root group */
        strcpy(names[i].name, gname);
        names[i].type = H5O_TYPE_GROUP;

        /* Create a group */
        group = H5Gcreate2(file, gname, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
        CHECK(group, FAIL, "H5Gcreate2");

        /* Close a group */
        ret = H5Gclose(group);
        CHECK(ret, FAIL, "H5Gclose");
    } /* end for */

    /* Create a dataset  */
    dataset = H5Dcreate2(file, "Dataset1", H5T_STD_U32LE, sid, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(dataset, FAIL, "H5Dcreate2");

    /* Add the name to the list of objects in the root group */
    strcpy(names[ITER_NGROUPS].name, "Dataset1");
    names[ITER_NGROUPS].type = H5O_TYPE_DATASET;

    /* Close Dataset */
    ret = H5Dclose(dataset);
    CHECK(ret, FAIL, "H5Dclose");

    /* Close Dataspace */
    ret = H5Sclose(sid);
    CHECK(ret, FAIL, "H5Sclose");

    /* Create a datatype */
    tid = H5Tcreate(H5T_COMPOUND, sizeof(s1_t));
    CHECK(tid, FAIL, "H5Tcreate");

    /* Insert fields */
    ret = H5Tinsert(tid, "a", HOFFSET(s1_t, a), H5T_NATIVE_INT);
    CHECK(ret, FAIL, "H5Tinsert");

    ret = H5Tinsert(tid, "b", HOFFSET(s1_t, b), H5T_NATIVE_INT);
    CHECK(ret, FAIL, "H5Tinsert");

    ret = H5Tinsert(tid, "c", HOFFSET(s1_t, c), H5T_NATIVE_FLOAT);
    CHECK(ret, FAIL, "H5Tinsert");

    /* Save datatype for later */
    ret = H5Tcommit2(file, "Datatype1", tid, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Tcommit2");

    /* Add the name to the list of objects in the root group */
    strcpy(names[ITER_NGROUPS + 1].name, "Datatype1");
    names[ITER_NGROUPS + 1].type = H5O_TYPE_NAMED_DATATYPE;

    /* Close datatype */
    ret = H5Tclose(tid);
    CHECK(ret, FAIL, "H5Tclose");

    /* Need to sort the names in the root group, cause that's what the library does */
    qsort(names, (size_t)(ITER_NGROUPS + 2), sizeof(iter_info), iter_strcmp2);

    /* Iterate through the file to see members of the root group */
    curr_name = &names[0];
    ret       = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, NULL, liter_cb2, curr_name);
    CHECK(ret, FAIL, "H5Literate2");
    for (i = 1; i < 100; i++) {
        hsize_t idx = (hsize_t)i;

        curr_name = &names[i];
        ret       = H5Literate2(file, H5_INDEX_NAME, H5_ITER_INC, &idx, liter_cb2, curr_name);
        CHECK(ret, FAIL, "H5Literate2");
    } /* end for */

    /* Close file */
    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Release memory */
    free(names);
} /* test_iterate_group_large() */

/****************************************************************
**
**  test_grp_memb_funcs(): Test group member information
**                         functionality
**
****************************************************************/
static void
test_grp_memb_funcs(hid_t fapl)
{
    hid_t      file;                     /* File ID */
    hid_t      dataset;                  /* Dataset ID */
    hid_t      datatype;                 /* Common datatype ID */
    hid_t      filespace;                /* Common dataspace ID */
    hid_t      root_group, grp;          /* Root group ID */
    int        i;                        /* counting variable */
    char       name[NAMELEN];            /* temporary name buffer */
    char      *dnames[NDATASETS + 2];    /* Names of the datasets created */
    char      *obj_names[NDATASETS + 2]; /* Names of the objects in group */
    char       dataset_name[NAMELEN];    /* dataset name */
    ssize_t    name_len;                 /* Length of object's name */
    H5G_info_t ginfo;                    /* Buffer for querying object's info */
    herr_t     ret = SUCCEED;            /* Generic return value */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Group Member Information Functionality\n"));

    /* Create the test file with the datasets */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    datatype = H5Tcopy(H5T_NATIVE_INT);
    CHECK(datatype, FAIL, "H5Tcopy");

    filespace = H5Screate(H5S_SCALAR);
    CHECK(filespace, FAIL, "H5Screate");

    for (i = 0; i < NDATASETS; i++) {
        snprintf(name, sizeof(name), "Dataset %d", i);
        dataset = H5Dcreate2(file, name, datatype, filespace, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
        CHECK(dataset, FAIL, "H5Dcreate2");

        /* Keep a copy of the dataset names around for later */
        dnames[i] = strdup(name);
        CHECK_PTR(dnames[i], "strdup");

        ret = H5Dclose(dataset);
        CHECK(ret, FAIL, "H5Dclose");
    } /* end for */

    /* Create a group and named datatype under root group for testing */
    grp = H5Gcreate2(file, "grp", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Gcreate2");

    dnames[NDATASETS] = strdup("grp");
    CHECK_PTR(dnames[NDATASETS], "strdup");

    ret = H5Tcommit2(file, "dtype", datatype, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Tcommit2");

    dnames[NDATASETS + 1] = strdup("dtype");
    CHECK_PTR(dnames[NDATASETS], "strdup");

    /* Close everything up */
    ret = H5Tclose(datatype);
    CHECK(ret, FAIL, "H5Tclose");

    ret = H5Gclose(grp);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Sclose(filespace);
    CHECK(ret, FAIL, "H5Sclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Sort the dataset names */
    qsort(dnames, (size_t)(NDATASETS + 2), sizeof(char *), iter_strcmp);

    /* Iterate through the datasets in the root group in various ways */
    file = H5Fopen(DATAFILE, H5F_ACC_RDONLY, fapl);
    CHECK(file, FAIL, "H5Fopen");

    /* These two functions, H5Oget_info_by_idx and H5Lget_name_by_idx, actually
     * iterate through B-tree for group members in internal library design.
     */
    root_group = H5Gopen2(file, "/", H5P_DEFAULT);
    CHECK(root_group, FAIL, "H5Gopen2");

    ret = H5Gget_info(root_group, &ginfo);
    CHECK(ret, FAIL, "H5Gget_info");
    VERIFY(ginfo.nlinks, (NDATASETS + 2), "H5Gget_info");

    for (i = 0; i < (int)ginfo.nlinks; i++) {
        H5O_info2_t oinfo;            /* Object info */
        char        non_null_buf[80]; /* Buffer to test non-null buffer calls */
        char       *buf_ptr;          /* To pass mid-string */

        /* Test with NULL for name, to query length */
        name_len = H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, NULL,
                                      (size_t)NAMELEN, H5P_DEFAULT);
        CHECK(name_len, FAIL, "H5Lget_name_by_idx");

        ret = (herr_t)H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i,
                                         dataset_name, (size_t)(name_len + 1), H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_name_by_idx");

        /* Double-check that the length is the same */
        VERIFY(ret, name_len, "H5Lget_name_by_idx");

        /* Test with non-null buffer for name and 0 for size */
        strcpy(non_null_buf, NON_NULL_BUF);
        buf_ptr = &non_null_buf[4];
        ret = (herr_t)H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, buf_ptr, 0,
                                         H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_name_by_idx");
        VERIFY(ret, name_len, "H5Lget_name_by_idx");
        VERIFY(strcmp(non_null_buf, NON_NULL_BUF), 0, "H5Lget_name_by_idx");

        /* Keep a copy of the dataset names around for later */
        obj_names[i] = strdup(dataset_name);
        CHECK_PTR(obj_names[i], "strdup");

        ret = H5Oget_info_by_idx3(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &oinfo,
                                  H5O_INFO_BASIC, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Oget_info_by_idx3");

        if (!strcmp(dataset_name, "grp"))
            VERIFY(oinfo.type, H5O_TYPE_GROUP, "H5Lget_name_by_idx");
        if (!strcmp(dataset_name, "dtype"))
            VERIFY(oinfo.type, H5O_TYPE_NAMED_DATATYPE, "H5Lget_name_by_idx");
        if (!strncmp(dataset_name, "Dataset", (size_t)7))
            VERIFY(oinfo.type, H5O_TYPE_DATASET, "H5Lget_name_by_idx");
    } /* end for */

    H5E_BEGIN_TRY
    {
        ret =
            (herr_t)H5Lget_name_by_idx(root_group, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)(NDATASETS + 3),
                                       dataset_name, (size_t)NAMELEN, H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(ret, FAIL, "H5Lget_name_by_idx");

    /* Sort the dataset names */
    qsort(obj_names, (size_t)(NDATASETS + 2), sizeof(char *), iter_strcmp);

    /* Compare object names */
    for (i = 0; i < (int)ginfo.nlinks; i++) {
        ret = strcmp(dnames[i], obj_names[i]);
        VERIFY(ret, 0, "strcmp");
    } /* end for */

    ret = H5Gclose(root_group);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");

    /* Free the dataset names */
    for (i = 0; i < (NDATASETS + 2); i++) {
        free(dnames[i]);
        free(obj_names[i]);
    } /* end for */
} /* test_grp_memb_funcs() */

/****************************************************************
**
**  test_links(): Test soft and hard link iteration
**
****************************************************************/
static void
test_links(hid_t fapl)
{
    hid_t      file;              /* File ID */
    char       obj_name[NAMELEN]; /* Names of the object in group */
    ssize_t    name_len;          /* Length of object's name */
    hid_t      gid, gid1;
    H5G_info_t ginfo; /* Buffer for querying object's info */
    hsize_t    i;
    herr_t     ret; /* Generic return value */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Soft and Hard Link Iteration Functionality\n"));

    /* Create the test file with the datasets */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    /* create groups */
    gid = H5Gcreate2(file, "/g1", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(gid, FAIL, "H5Gcreate2");

    gid1 = H5Gcreate2(file, "/g1/g1.1", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(gid1, FAIL, "H5Gcreate2");

    /* create soft and hard links to the group "/g1". */
    ret = H5Lcreate_soft("something", gid, "softlink", H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Lcreate_soft");

    ret = H5Lcreate_hard(gid, "/g1", H5L_SAME_LOC, "hardlink", H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Lcreate_hard");

    ret = H5Gget_info(gid, &ginfo);
    CHECK(ret, FAIL, "H5Gget_info");
    VERIFY(ginfo.nlinks, 3, "H5Gget_info");

    /* Test these two functions, H5Oget_info_by_idx and H5Lget_name_by_idx */
    for (i = 0; i < ginfo.nlinks; i++) {
        H5O_info2_t oinfo; /* Object info */
        H5L_info2_t linfo; /* Link info */

        /* Get link name */
        name_len = H5Lget_name_by_idx(gid, ".", H5_INDEX_NAME, H5_ITER_INC, i, obj_name, (size_t)NAMELEN,
                                      H5P_DEFAULT);
        CHECK(name_len, FAIL, "H5Lget_name_by_idx");

        /* Get link type */
        ret = H5Lget_info_by_idx2(gid, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &linfo, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_info_by_idx2");

        /* Get object type */
        if (linfo.type == H5L_TYPE_HARD) {
            ret = H5Oget_info_by_idx3(gid, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &oinfo,
                                      H5O_INFO_BASIC, H5P_DEFAULT);
            CHECK(ret, FAIL, "H5Oget_info_by_idx3");
        } /* end if */

        if (!strcmp(obj_name, "g1.1"))
            VERIFY(oinfo.type, H5O_TYPE_GROUP, "H5Lget_name_by_idx");
        else if (!strcmp(obj_name, "hardlink"))
            VERIFY(oinfo.type, H5O_TYPE_GROUP, "H5Lget_name_by_idx");
        else if (!strcmp(obj_name, "softlink"))
            VERIFY(linfo.type, H5L_TYPE_SOFT, "H5Lget_name_by_idx");
        else
            ERROR("unknown object name");
    } /* end for */

    ret = H5Gclose(gid);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Gclose(gid1);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");
} /* test_links() */

static herr_t
test_corrupted_attnamelen_iter_op(hid_t H5_ATTR_UNUSED location_id, const char H5_ATTR_UNUSED *attr_name,
                                  const H5A_info_t H5_ATTR_UNUSED *ainfo, void H5_ATTR_UNUSED *op_data)
{
    return H5_ITER_CONT;
}

/*-------------------------------------------------------------------------
 * Function:    find_err_msg_cb
 *
 * Purpose:     Callback function to find the given error message.
 *              Helper function for test_corrupted_attnamelen().
 *
 * Return:      H5_ITER_STOP when the message is found
 *              H5_ITER_CONT, otherwise
 *
 *-------------------------------------------------------------------------
 */
static int
find_err_msg_cb(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err_desc, void *_client_data)
{
    int             status       = H5_ITER_CONT;
    searched_err_t *searched_err = (searched_err_t *)_client_data;

    if (searched_err == NULL)
        return H5_ITER_ERROR;

    /* If the searched error message is found, stop the iteration */
    if (err_desc->desc != NULL && strcmp(err_desc->desc, searched_err->message) == 0) {
        searched_err->found = true;
        status              = H5_ITER_STOP;
    }

    return status;
} /* end find_err_msg_cb() */

/**************************************************************************
**
**  test_corrupted_attnamelen(): Test the fix for the JIRA issue HDFFV-10588,
**                      where corrupted attribute's name length can be
**                      detected and invalid read can be avoided.
**
**************************************************************************/
static void
test_corrupted_attnamelen(void)
{
    hid_t          fid = H5I_INVALID_HID; /* File ID */
    hid_t          did = H5I_INVALID_HID; /* Dataset ID */
    searched_err_t err_caught;            /* Data to be passed to callback func */
    int            err_status;            /* Status returned by H5Aiterate2 */
    herr_t         ret;                   /* Return value */
    bool           vol_is_native;
    bool           driver_is_default_compatible;
    const char    *testfile = H5_get_srcdir_filename(CORRUPTED_ATNAMELEN_FILE); /* Corrected test file name */

    /* The error message produced when the failure occurs
     *
     * FIXME: This is incredibly fragile!
     */
    const char *err_message = "ran off end of input buffer while decoding";

    /* Output message about test being performed */
    MESSAGE(5, ("Testing the Handling of Corrupted Attribute's Name Length\n"));

    /* Check if native VOL is being used */
    CHECK(h5_using_native_vol(H5P_DEFAULT, H5I_INVALID_HID, &vol_is_native), FAIL, "h5_using_native_vol");
    if (!vol_is_native) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    ret = h5_driver_is_default_vfd_compatible(H5P_DEFAULT, &driver_is_default_compatible);
    CHECK(ret, FAIL, "h5_driver_is_default_vfd_compatible");

    if (!driver_is_default_compatible) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    fid = H5Fopen(testfile, H5F_ACC_RDONLY, H5P_DEFAULT);
    CHECK(fid, FAIL, "H5Fopen");

    /* Open the dataset */
    did = H5Dopen2(fid, DSET_NAME, H5P_DEFAULT);
    CHECK(did, FAIL, "H5Dopen2");

    /* Call H5Aiterate2 to trigger the failure in HDFFV-10588.  Failure should
       occur in the decoding stage, so some arguments are not needed. */
    err_status = H5Aiterate2(did, H5_INDEX_NAME, H5_ITER_INC, NULL, test_corrupted_attnamelen_iter_op, NULL);
    VERIFY(err_status, FAIL, "H5Aiterate2");

    /* Make sure the intended error was caught */
    if (err_status == -1) {
        /* Initialize client data */
        strcpy(err_caught.message, err_message);
        err_caught.found = false;

        /* Look for the correct error message */
        ret = H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, find_err_msg_cb, &err_caught);
        CHECK(ret, FAIL, "H5Ewalk2");

        /* Fail if the indicated message is not found */
        CHECK(err_caught.found, false, "test_corrupted_attnamelen: Expected error not found");
    }

    /* Close the dataset and file */
    ret = H5Dclose(did);
    CHECK(ret, FAIL, "H5Dclose");

    ret = H5Fclose(fid);
    CHECK(ret, FAIL, "H5Fclose");

} /* test_corrupted_attnamelen() */

/* Files used by test_corrupted_disk_dtype_size */
#define DTSIZE_FILE      "titerate_dtsize.h5"
#define DTSIZE_COPY_FILE "titerate_dtsize_copy.h5"
#define DTSIZE_ATTR      "attr"

/* Overwrite the size field of every encoded datatype message of class 'cls' with first flag
 * nibble 'flag' (any nibble if 'flag' is negative) and size 'old_size'. Returns the number of
 * messages patched. */
static int
patch_dtype_size(const char *filename, unsigned cls, int flag, uint32_t old_size, uint32_t new_size)
{
    FILE          *fp = NULL;
    unsigned char *buf;
    long           len;
    int            close_ret;
    int            seek_ret;
    int            npatched = 0;

    fp = fopen(filename, "r+b");
    CHECK_PTR(fp, "fopen");
    if (!fp)
        return 0;
    seek_ret = fseek(fp, 0, SEEK_END);
    CHECK_I(seek_ret, "fseek");
    len = ftell(fp);
    CHECK_I(len, "ftell");
    rewind(fp);
    buf = (unsigned char *)malloc((size_t)len);
    CHECK_PTR(buf, "malloc");
    if (!buf) {
        fclose(fp);
        return 0;
    }
    if (fread(buf, 1, (size_t)len, fp) != (size_t)len)
        TestErrPrintf("fread failed\n");

    for (long i = 0; i + 8 <= len; i++) {
        uint32_t sz = (uint32_t)buf[i + 4] | ((uint32_t)buf[i + 5] << 8) | ((uint32_t)buf[i + 6] << 16) |
                      ((uint32_t)buf[i + 7] << 24);

        if ((unsigned)(buf[i] & 0x0f) == cls && (flag < 0 || (int)(buf[i + 1] & 0x0f) == flag) &&
            sz == old_size) {
            buf[i + 4] = (unsigned char)(new_size & 0xff);
            buf[i + 5] = (unsigned char)((new_size >> 8) & 0xff);
            buf[i + 6] = (unsigned char)((new_size >> 16) & 0xff);
            buf[i + 7] = (unsigned char)((new_size >> 24) & 0xff);
            npatched++;
        }
    }

    rewind(fp);
    if (fwrite(buf, 1, (size_t)len, fp) != (size_t)len)
        TestErrPrintf("fwrite failed\n");
    close_ret = fclose(fp);
    CHECK_I(close_ret, "fclose");
    free(buf);

    return npatched;
}

/* H5Ewalk2 callback: record whether any frame carries the "bad size" minor error */
static int
find_badsize_cb(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err_desc, void *_client_data)
{
    if (err_desc->min_num == H5E_BADSIZE)
        *(bool *)_client_data = true;
    return H5_ITER_CONT;
}

/* Return true if the current error stack contains a "bad size" minor error */
static bool
has_badsize_err(void)
{
    bool found = false;

    CHECK_I(H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, find_badsize_cb, &found), "H5Ewalk2");
    return found;
}

/* Create a file with one attribute of type 'tid' on the root group or on group "/g" */
static void
create_dtype_size_file(hid_t tid, bool on_root, hid_t fcpl)
{
    hid_t fid, gid = H5I_INVALID_HID, sid, aid, loc;

    fid = H5Fcreate(DTSIZE_FILE, H5F_ACC_TRUNC, fcpl, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fcreate");
    loc = fid;
    if (!on_root) {
        gid = H5Gcreate2(fid, "g", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
        CHECK(gid, H5I_INVALID_HID, "H5Gcreate2");
        loc = gid;
    }
    sid = H5Screate(H5S_SCALAR);
    CHECK(sid, H5I_INVALID_HID, "H5Screate");
    aid = H5Acreate2(loc, DTSIZE_ATTR, tid, sid, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(aid, H5I_INVALID_HID, "H5Acreate2");
    CHECK_I(H5Aclose(aid), "H5Aclose");
    CHECK_I(H5Sclose(sid), "H5Sclose");
    if (!on_root)
        CHECK_I(H5Gclose(gid), "H5Gclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
}

/* Check that the file made by create_dtype_size_file() and then corrupted is rejected cleanly */
static void
check_dtype_size_rejected(const char *obj_name, hid_t memtype)
{
    hid_t   fid, aid, dst;
    uint8_t rbuf[256];
    herr_t  ret;
    bool    badsize;

    memset(rbuf, 0, sizeof(rbuf));

    H5E_BEGIN_TRY
    {
        fid = H5Fopen(DTSIZE_FILE, H5F_ACC_RDWR, H5P_DEFAULT);
    }
    H5E_END_TRY
    if (fid < 0) {
        /* rejected when opening the file */
        badsize = has_badsize_err();
        VERIFY(badsize, true, "bad size error from H5Fopen");
        return;
    }

    for (int by_idx = 0; by_idx < 2; by_idx++) {
        H5E_BEGIN_TRY
        {
            if (by_idx)
                aid = H5Aopen_by_idx(fid, obj_name, H5_INDEX_NAME, H5_ITER_INC, 0, H5P_DEFAULT, H5P_DEFAULT);
            else
                aid = H5Aopen_by_name(fid, obj_name, DTSIZE_ATTR, H5P_DEFAULT, H5P_DEFAULT);
        }
        H5E_END_TRY
        if (aid >= 0) {
            /* Should not happen, but make sure that the I/O paths do not touch bad memory */
            TestErrPrintf("corrupted attribute datatype was accepted by H5Aopen\n");
            H5E_BEGIN_TRY
            {
                ret = H5Aread(aid, memtype, rbuf);
                VERIFY(ret < 0, true, "H5Aread");
                ret = H5Awrite(aid, memtype, rbuf);
                VERIFY(ret < 0, true, "H5Awrite");
            }
            H5E_END_TRY
            CHECK_I(H5Aclose(aid), "H5Aclose");
        }
        else {
            badsize = has_badsize_err();
            VERIFY(badsize, true, "bad size error from H5Aopen");
        }
    }

    dst = H5Fcreate(DTSIZE_COPY_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(dst, H5I_INVALID_HID, "H5Fcreate");
    H5E_BEGIN_TRY
    {
        ret = H5Ocopy(fid, obj_name, dst, "copy", H5P_DEFAULT, H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(ret < 0, true, "H5Ocopy of corrupted attribute");
    CHECK_I(H5Fclose(dst), "H5Fclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
}

/* Check that the file made by create_dtype_size_file() can be opened, read and copied */
static void
check_dtype_size_accepted(const char *obj_name, hid_t memtype, void *rbuf)
{
    hid_t fid, aid, sid, dst, aid2;

    fid = H5Fopen(DTSIZE_FILE, H5F_ACC_RDWR, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fopen");
    aid = H5Aopen_by_name(fid, obj_name, DTSIZE_ATTR, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(aid, H5I_INVALID_HID, "H5Aopen_by_name");
    CHECK_I(H5Aread(aid, memtype, rbuf), "H5Aread");
    if (H5Tdetect_class(memtype, H5T_VLEN) > 0) {
        sid = H5Screate(H5S_SCALAR);
        CHECK(sid, H5I_INVALID_HID, "H5Screate");
        CHECK_I(H5Treclaim(memtype, sid, H5P_DEFAULT, rbuf), "H5Treclaim");
        CHECK_I(H5Sclose(sid), "H5Sclose");
    }
    CHECK_I(H5Aclose(aid), "H5Aclose");

    dst = H5Fcreate(DTSIZE_COPY_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(dst, H5I_INVALID_HID, "H5Fcreate");
    CHECK_I(H5Ocopy(fid, obj_name, dst, "copy", H5P_DEFAULT, H5P_DEFAULT), "H5Ocopy");
    aid2 = H5Aopen_by_name(dst, "copy", DTSIZE_ATTR, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(aid2, H5I_INVALID_HID, "H5Aopen_by_name (copy)");
    CHECK_I(H5Aclose(aid2), "H5Aclose");
    CHECK_I(H5Fclose(dst), "H5Fclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
}

/* A valid file with 'tid' on "/g" is accepted; if 'corrupt', the inner H5T_STD_REF size is then
 * patched to the in-memory size and the file must be rejected. */
static void
check_stdref_case(hid_t tid, hid_t fcpl, uint32_t stdref_disk, bool corrupt)
{
    uint64_t rbuf[32];

    memset(rbuf, 0, sizeof(rbuf));
    create_dtype_size_file(tid, false, fcpl);
    check_dtype_size_accepted("/g", tid, rbuf);
    if (corrupt) {
        VERIFY(patch_dtype_size(DTSIZE_FILE, 7, -1, stdref_disk, H5R_REF_BUF_SIZE), 1, "patch_dtype_size");
        check_dtype_size_rejected("/g", tid);
    }
}

/* Attribute corruption and positive controls for the address size of 'fcpl' */
static void
run_dtype_size_suite(hid_t fcpl, hid_t strtype)
{
    size_t   sizeof_addr = 8;
    uint32_t vl_disk, obj1_disk, reg1_disk, stdref_disk;
    hid_t    ctype, vltype, atype, inner;
    hsize_t  two = 2;

    CHECK_I(H5Pget_sizes(fcpl, &sizeof_addr, NULL), "H5Pget_sizes");
    vl_disk     = (uint32_t)(4 + sizeof_addr + 4);
    obj1_disk   = (uint32_t)sizeof_addr;
    reg1_disk   = (uint32_t)(sizeof_addr + 4);
    stdref_disk = (uint32_t)(4 + 2 + sizeof_addr + 4);

    /* Variable-length string attribute, on the root group and on a group */
    for (int on_root = 0; on_root < 2; on_root++) {
        static const uint32_t vl_sizes[] = {8, 15, 32};

        for (size_t u = 0; u < sizeof(vl_sizes) / sizeof(vl_sizes[0]); u++) {
            create_dtype_size_file(strtype, on_root != 0, fcpl);
            VERIFY(patch_dtype_size(DTSIZE_FILE, 9, 1, vl_disk, vl_sizes[u]), 1, "patch_dtype_size");
            check_dtype_size_rejected(on_root ? "/" : "/g", strtype);
        }
    }

    /* Compound attribute with H5R_OBJECT1 / H5R_DATASET_REGION1 members */
    for (unsigned kind = 0; kind < 2; kind++) {
        hid_t    reftype  = kind ? H5T_STD_REF_DSETREG : H5T_STD_REF_OBJ;
        uint32_t refsize  = kind ? reg1_disk : obj1_disk;
        uint32_t badsz[2] = {7, 16};

        ctype = H5Tcreate(H5T_COMPOUND, 24);
        CHECK(ctype, H5I_INVALID_HID, "H5Tcreate");
        CHECK_I(H5Tinsert(ctype, "a", 0, H5T_NATIVE_INT), "H5Tinsert");
        CHECK_I(H5Tinsert(ctype, "r", 8, reftype), "H5Tinsert");

        for (int b = 0; b < 2; b++) {
            create_dtype_size_file(ctype, false, fcpl);
            VERIFY(patch_dtype_size(DTSIZE_FILE, 7, (int)kind, refsize, badsz[b]), 1, "patch_dtype_size");
            check_dtype_size_rejected("/g", ctype);
        }
        CHECK_I(H5Tclose(ctype), "H5Tclose");
    }

    /* Positive control: compound members inserted out of ascending offset order */
    {
        uint8_t rbuf[64];

        memset(rbuf, 0, sizeof(rbuf));
        ctype = H5Tcreate(H5T_COMPOUND, 24);
        CHECK(ctype, H5I_INVALID_HID, "H5Tcreate");
        CHECK_I(H5Tinsert(ctype, "A", 16, H5T_STD_REF_OBJ), "H5Tinsert");
        CHECK_I(H5Tinsert(ctype, "B", 0, H5T_STD_REF_OBJ), "H5Tinsert");
        create_dtype_size_file(ctype, false, fcpl);
        check_dtype_size_accepted("/g", ctype, rbuf);
        CHECK_I(H5Tclose(ctype), "H5Tclose");

        /* Same with a variable-length member */
        ctype = H5Tcreate(H5T_COMPOUND, 24);
        CHECK(ctype, H5I_INVALID_HID, "H5Tcreate");
        CHECK_I(H5Tinsert(ctype, "A", 16, H5T_STD_REF_OBJ), "H5Tinsert");
        CHECK_I(H5Tinsert(ctype, "B", 0, strtype), "H5Tinsert");
        create_dtype_size_file(ctype, false, fcpl);
        check_dtype_size_accepted("/g", ctype, rbuf);
        CHECK_I(H5Tclose(ctype), "H5Tclose");
    }

    /* Positive control: variable-length sequence of revised references */
    {
        hvl_t rbuf[1];

        memset(rbuf, 0, sizeof(rbuf));
        vltype = H5Tvlen_create(H5T_STD_REF);
        CHECK(vltype, H5I_INVALID_HID, "H5Tvlen_create");
        create_dtype_size_file(vltype, false, fcpl);
        check_dtype_size_accepted("/g", vltype, rbuf);
        create_dtype_size_file(vltype, true, fcpl);
        check_dtype_size_accepted("/", vltype, rbuf);
        CHECK_I(H5Tclose(vltype), "H5Tclose");
    }

    /* Revised references inside a compound or an array, directly and under a variable-length type */
    for (int under_vlen = 0; under_vlen < 2; under_vlen++) {
        for (int use_array = 0; use_array < 2; use_array++) {
            if (use_array) {
                inner = H5Tarray_create2(H5T_STD_REF, 1, &two);
                CHECK(inner, H5I_INVALID_HID, "H5Tarray_create2");
            }
            else {
                inner = H5Tcreate(H5T_COMPOUND, H5R_REF_BUF_SIZE);
                CHECK(inner, H5I_INVALID_HID, "H5Tcreate");
                CHECK_I(H5Tinsert(inner, "r", 0, H5T_STD_REF), "H5Tinsert");
            }
            atype = inner;
            if (under_vlen) {
                atype = H5Tvlen_create(inner);
                CHECK(atype, H5I_INVALID_HID, "H5Tvlen_create");
            }
            check_stdref_case(atype, fcpl, stdref_disk, true);
            if (under_vlen)
                CHECK_I(H5Tclose(atype), "H5Tclose");
            CHECK_I(H5Tclose(inner), "H5Tclose");
        }
    }
}

/* Dataset, committed datatype and dense attribute coverage (default file creation properties) */
static void
run_dtype_object_tests(hid_t strtype)
{
    hid_t   fid, sid, did, tid, gid, aid, gcpl;
    uint8_t rbuf[64];
    bool    badsize;

    memset(rbuf, 0, sizeof(rbuf));
    sid = H5Screate(H5S_SCALAR);
    CHECK(sid, H5I_INVALID_HID, "H5Screate");

    /* Dataset with a variable-length string datatype */
    fid = H5Fcreate(DTSIZE_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fcreate");
    did = H5Dcreate2(fid, "d", strtype, sid, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(did, H5I_INVALID_HID, "H5Dcreate2");
    CHECK_I(H5Dclose(did), "H5Dclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
    VERIFY(patch_dtype_size(DTSIZE_FILE, 9, 1, 16, 8), 1, "patch_dtype_size");
    fid = H5Fopen(DTSIZE_FILE, H5F_ACC_RDWR, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fopen");
    H5E_BEGIN_TRY
    {
        did = H5Dopen2(fid, "d", H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(did < 0, true, "H5Dopen2 of corrupted dataset");
    badsize = has_badsize_err();
    VERIFY(badsize, true, "bad size error from H5Dopen2");
    CHECK_I(H5Fclose(fid), "H5Fclose");

    /* Committed datatype used by an attribute of a group that stores its attributes densely */
    gcpl = H5Pcreate(H5P_GROUP_CREATE);
    CHECK(gcpl, H5I_INVALID_HID, "H5Pcreate");
    CHECK_I(H5Pset_attr_phase_change(gcpl, 0, 0), "H5Pset_attr_phase_change");
    fid = H5Fcreate(DTSIZE_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fcreate");
    tid = H5Tcopy(strtype);
    CHECK(tid, H5I_INVALID_HID, "H5Tcopy");
    CHECK_I(H5Tcommit2(fid, "t", tid, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT), "H5Tcommit2");
    gid = H5Gcreate2(fid, "/g", H5P_DEFAULT, gcpl, H5P_DEFAULT);
    CHECK(gid, H5I_INVALID_HID, "H5Gcreate2");
    aid = H5Acreate2(gid, DTSIZE_ATTR, tid, sid, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(aid, H5I_INVALID_HID, "H5Acreate2");
    CHECK_I(H5Aclose(aid), "H5Aclose");
    CHECK_I(H5Gclose(gid), "H5Gclose");
    CHECK_I(H5Tclose(tid), "H5Tclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
    CHECK_I(H5Pclose(gcpl), "H5Pclose");

    /* Valid file */
    fid = H5Fopen(DTSIZE_FILE, H5F_ACC_RDWR, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fopen");
    tid = H5Topen2(fid, "t", H5P_DEFAULT);
    CHECK(tid, H5I_INVALID_HID, "H5Topen2");
    CHECK_I(H5Tclose(tid), "H5Tclose");
    CHECK_I(H5Fclose(fid), "H5Fclose");
    check_dtype_size_accepted("/g", strtype, rbuf);

    /* Corrupted file */
    VERIFY(patch_dtype_size(DTSIZE_FILE, 9, 1, 16, 8), 1, "patch_dtype_size");
    fid = H5Fopen(DTSIZE_FILE, H5F_ACC_RDWR, H5P_DEFAULT);
    CHECK(fid, H5I_INVALID_HID, "H5Fopen");
    H5E_BEGIN_TRY
    {
        tid = H5Topen2(fid, "t", H5P_DEFAULT);
    }
    H5E_END_TRY
    VERIFY(tid < 0, true, "H5Topen2 of corrupted committed datatype");
    badsize = has_badsize_err();
    VERIFY(badsize, true, "bad size error from H5Topen2");
    CHECK_I(H5Fclose(fid), "H5Fclose");
    check_dtype_size_rejected("/g", strtype);

    CHECK_I(H5Sclose(sid), "H5Sclose");
}

/****************************************************************
**
**  test_corrupted_disk_dtype_size(): Test that reference and
**      variable-length datatypes whose encoded size disagrees with
**      the file's on-disk representation are rejected, and that
**      valid files with unusual layouts are still accepted.
**
****************************************************************/
static void
test_corrupted_disk_dtype_size(void)
{
    bool   vol_is_native;
    bool   driver_is_default_compatible;
    hid_t  strtype, fcpl8, fcpl4;
    herr_t ret;

    MESSAGE(5, ("Testing the Handling of Corrupted On-Disk Reference and VL Datatype Sizes\n"));

    CHECK(h5_using_native_vol(H5P_DEFAULT, H5I_INVALID_HID, &vol_is_native), FAIL, "h5_using_native_vol");
    if (!vol_is_native) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }
    ret = h5_driver_is_default_vfd_compatible(H5P_DEFAULT, &driver_is_default_compatible);
    CHECK(ret, FAIL, "h5_driver_is_default_vfd_compatible");
    if (!driver_is_default_compatible) {
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    strtype = H5Tcopy(H5T_C_S1);
    CHECK(strtype, H5I_INVALID_HID, "H5Tcopy");
    CHECK_I(H5Tset_size(strtype, H5T_VARIABLE), "H5Tset_size");

    /* H5Pget_sizes() needs a real property list, so use an explicit default one for 8-byte addresses */
    fcpl8 = H5Pcreate(H5P_FILE_CREATE);
    CHECK(fcpl8, H5I_INVALID_HID, "H5Pcreate");
    fcpl4 = H5Pcreate(H5P_FILE_CREATE);
    CHECK(fcpl4, H5I_INVALID_HID, "H5Pcreate");
    CHECK_I(H5Pset_sizes(fcpl4, 4, 4), "H5Pset_sizes");

    run_dtype_size_suite(fcpl8, strtype);
    run_dtype_size_suite(fcpl4, strtype);
    run_dtype_object_tests(strtype);

    CHECK_I(H5Pclose(fcpl8), "H5Pclose");
    CHECK_I(H5Pclose(fcpl4), "H5Pclose");
    CHECK_I(H5Tclose(strtype), "H5Tclose");
    remove(DTSIZE_FILE);
    remove(DTSIZE_COPY_FILE);
} /* test_corrupted_disk_dtype_size() */

#ifndef H5_NO_DEPRECATED_SYMBOLS
/****************************************************************
**
**  test_links_deprec(): Test soft and hard link iteration
**
****************************************************************/
static void
test_links_deprec(hid_t fapl)
{
    hid_t      file;              /* File ID */
    char       obj_name[NAMELEN]; /* Names of the object in group */
    ssize_t    name_len;          /* Length of object's name */
    hid_t      gid, gid1;
    H5G_info_t ginfo; /* Buffer for querying object's info */
    hsize_t    i;
    bool       vol_is_native;
    herr_t     ret; /* Generic return value */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Soft and Hard Link Iteration Functionality Using Deprecated Routines\n"));

    /* Create the test file with the datasets */
    file = H5Fcreate(DATAFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl);
    CHECK(file, FAIL, "H5Fcreate");

    /* Check if native VOL is being used */
    CHECK(h5_using_native_vol(fapl, file, &vol_is_native), FAIL, "h5_using_native_vol");
    if (!vol_is_native) {
        CHECK(H5Fclose(file), FAIL, "H5Fclose");
        MESSAGE(5, (" -- SKIPPED --\n"));
        return;
    }

    /* create groups */
    gid = H5Gcreate2(file, "/g1", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(gid, FAIL, "H5Gcreate2");

    gid1 = H5Gcreate2(file, "/g1/g1.1", H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    CHECK(gid1, FAIL, "H5Gcreate2");

    /* create soft and hard links to the group "/g1". */
    ret = H5Lcreate_soft("something", gid, "softlink", H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Lcreate_soft");

    ret = H5Lcreate_hard(gid, "/g1", H5L_SAME_LOC, "hardlink", H5P_DEFAULT, H5P_DEFAULT);
    CHECK(ret, FAIL, "H5Lcreate_hard");

    ret = H5Gget_info(gid, &ginfo);
    CHECK(ret, FAIL, "H5Gget_info");
    VERIFY(ginfo.nlinks, 3, "H5Gget_info");

    /* Test these two functions, H5Oget_info_by_idx and H5Lget_name_by_idx */
    for (i = 0; i < ginfo.nlinks; i++) {
        H5O_info2_t oinfo; /* Object info */
        H5L_info2_t linfo; /* Link info */

        /* Get link name */
        name_len = H5Lget_name_by_idx(gid, ".", H5_INDEX_NAME, H5_ITER_INC, i, obj_name, (size_t)NAMELEN,
                                      H5P_DEFAULT);
        CHECK(name_len, FAIL, "H5Lget_name_by_idx");

        /* Get link type */
        ret = H5Lget_info_by_idx2(gid, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &linfo, H5P_DEFAULT);
        CHECK(ret, FAIL, "H5Lget_info_by_idx1");

        /* Get object type */
        if (linfo.type == H5L_TYPE_HARD) {
            ret = H5Oget_info_by_idx3(gid, ".", H5_INDEX_NAME, H5_ITER_INC, (hsize_t)i, &oinfo,
                                      H5O_INFO_BASIC, H5P_DEFAULT);
            CHECK(ret, FAIL, "H5Oget_info_by_idx");
        } /* end if */

        if (!strcmp(obj_name, "g1.1"))
            VERIFY(oinfo.type, H5O_TYPE_GROUP, "H5Lget_name_by_idx");
        else if (!strcmp(obj_name, "hardlink"))
            VERIFY(oinfo.type, H5O_TYPE_GROUP, "H5Lget_name_by_idx");
        else if (!strcmp(obj_name, "softlink"))
            VERIFY(linfo.type, H5L_TYPE_SOFT, "H5Lget_name_by_idx");
        else
            ERROR("unknown object name");
    } /* end for */

    ret = H5Gclose(gid);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Gclose(gid1);
    CHECK(ret, FAIL, "H5Gclose");

    ret = H5Fclose(file);
    CHECK(ret, FAIL, "H5Fclose");
} /* test_links_deprec() */
#endif

/****************************************************************
**
**  test_iterate(): Main iteration testing routine.
**
****************************************************************/
void
test_iterate(void H5_ATTR_UNUSED *params)
{
    hid_t    fapl, fapl2; /* File access property lists */
    unsigned new_format;  /* Whether to use the new format or not */
    herr_t   ret;         /* Generic return value */

    /* Output message about test being performed */
    MESSAGE(5, ("Testing Iteration Operations\n"));

    /* Get the default FAPL */
    fapl = H5Pcreate(H5P_FILE_ACCESS);
    CHECK(fapl, FAIL, "H5Pcreate");

    /* Copy the file access property list */
    fapl2 = H5Pcopy(fapl);
    CHECK(fapl2, FAIL, "H5Pcopy");

    /* Set the "use the latest version of the format" bounds for creating objects in the file */
    ret = H5Pset_libver_bounds(fapl2, H5F_LIBVER_LATEST, H5F_LIBVER_LATEST);
    CHECK(ret, FAIL, "H5Pset_libver_bounds");

    /* These next tests use the same file */
    for (new_format = false; new_format <= true; new_format++) {
        test_iter_group(new_format ? fapl2 : fapl, new_format); /* Test group iteration */
        test_iter_group_large(new_format ? fapl2 : fapl); /* Test group iteration for large # of objects */
        test_iter_attr(new_format ? fapl2 : fapl, new_format); /* Test attribute iteration */
        test_grp_memb_funcs(new_format ? fapl2 : fapl);        /* Test group member information functions */
        test_links(new_format ? fapl2 : fapl);                 /* Test soft and hard link iteration */
#ifndef H5_NO_DEPRECATED_SYMBOLS
        test_links_deprec(new_format ? fapl2 : fapl); /* Test soft and hard link iteration */
#endif
    } /* end for */

    /* Test the fix for issue HDFFV-10588 */
    test_corrupted_attnamelen();
    test_corrupted_disk_dtype_size();

    /* Close FAPLs */
    ret = H5Pclose(fapl);
    CHECK(ret, FAIL, "H5Pclose");
    ret = H5Pclose(fapl2);
    CHECK(ret, FAIL, "H5Pclose");
} /* test_iterate() */

/*-------------------------------------------------------------------------
 * Function:    cleanup_iterate
 *
 * Purpose:    Cleanup temporary test files
 *
 * Return:    none
 *
 *-------------------------------------------------------------------------
 */
void
cleanup_iterate(void H5_ATTR_UNUSED *params)
{
    if (GetTestCleanup()) {
        H5E_BEGIN_TRY
        {
            H5Fdelete(DATAFILE, H5P_DEFAULT);
        }
        H5E_END_TRY
    }
}

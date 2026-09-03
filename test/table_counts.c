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

/* Regression tests for table builders with inconsistent stored counts. */
#include "h5test.h"
#define H5A_FRIEND
#define H5B2_FRIEND
#define H5G_FRIEND
#define H5O_FRIEND
#include "H5ACprivate.h"
#include "H5Apkg.h"
#include "H5B2pkg.h"
#include "H5Gpkg.h"
#include "H5Opkg.h"
#include "H5CXprivate.h"
#include "H5VLnative_private.h"

#define NRECORDS 40

static const char *FILENAME[] = {"table_counts", NULL};

typedef struct {
    const char *msg;
    bool        found;
} error_msg_search_t;

static herr_t
error_stack_has_msg_cb(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err_desc, void *client_data)
{
    error_msg_search_t *search = (error_msg_search_t *)client_data;

    if (err_desc->desc && strstr(err_desc->desc, search->msg))
        search->found = true;
    return 0;
}

static bool
error_stack_has_msg(const char *msg)
{
    error_msg_search_t search = {msg, false};

    if (H5Ewalk2(H5E_DEFAULT, H5E_WALK_DOWNWARD, error_stack_has_msg_cb, &search) < 0)
        return false;
    return search.found;
}

static herr_t
check_link(const H5O_link_t *lnk, void *op_data)
{
    unsigned *seen = (unsigned *)op_data;
    char      expected[32];

    snprintf(expected, sizeof(expected), "link%02u", *seen);
    if (strcmp(lnk->name, expected))
        return FAIL;
    (*seen)++;
    return SUCCEED;
}

/* Exact capacity left by H5A__attr_table_extend() when growing from empty. */
static size_t
expected_attr_capacity(unsigned nrecords)
{
    size_t cap = H5A_ATTR_TABLE_INIT_SIZE;

    if (nrecords == 0)
        return 0;
    while (cap < (size_t)nrecords)
        cap *= 2;
    return cap;
}

/* Alter only in-memory counts and restore them before closing the file. This
 * reaches the builders directly, including compact counts normally derived
 * from the object header, without relying on a particular disk encoding.
 */
static int
test_table_counts(bool attributes, bool dense, unsigned nrecords, hid_t fapl)
{
    hid_t            file = H5I_INVALID_HID, group = H5I_INVALID_HID;
    hid_t            gcpl = H5I_INVALID_HID, space = H5I_INVALID_HID, attr = H5I_INVALID_HID;
    H5G_t           *grp;
    H5O_loc_t       *oloc;
    H5O_linfo_t      linfo;
    H5O_ainfo_t      ainfo;
    H5B2_t          *bt2              = NULL;
    H5G_link_table_t ltable           = {0, NULL};
    H5A_attr_table_t atable           = {0, 0, NULL};
    H5CX_node_t      api_ctx          = {{0}, NULL};
    bool             pushed           = false;
    bool             is_native        = false;
    hsize_t          saved_count      = 0;
    unsigned         saved_node_count = 0;
    const hsize_t    counts[]         = {
        0, 1, nrecords - 1, nrecords, nrecords + 1, (hsize_t)0x3ffffffd, (hsize_t)0x3fffffff, HSIZET_MAX};
    const char *kind;
    const char *expected_err;
    char        filename[1024];
    char        name[32];
    char        title[96];
    herr_t      status;
    unsigned    seen;

    if (nrecords < 1 || (attributes && !dense))
        TEST_ERROR;
    if (attributes) {
        kind         = "dense attribute";
        expected_err = "dense attribute index record count does not match the attributes found";
    }
    else if (dense) {
        kind         = "dense link";
        expected_err = "dense link count does not match the links found";
    }
    else {
        kind         = "compact link";
        expected_err = "compact link count does not match the links found";
    }
    snprintf(title, sizeof(title), "%s tables with fabricated counts (%u records)", kind, nrecords);
    TESTING(title);

    if (NULL == h5_fixname(FILENAME[0], fapl, filename, sizeof(filename)))
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if (h5_using_native_vol(fapl, file, &is_native) < 0)
        TEST_ERROR;
    if (!is_native) {
        if (H5Fclose(file) < 0)
            TEST_ERROR;
        file = H5I_INVALID_HID;
        SKIPPED();
        puts("    Test requires a native terminal VOL connector");
        return 0;
    }

    if ((gcpl = H5Pcreate(H5P_GROUP_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_link_creation_order(gcpl, H5P_CRT_ORDER_TRACKED) < 0)
        TEST_ERROR;
    if (H5Pset_link_phase_change(gcpl, dense ? 0 : nrecords + 1, 0) < 0)
        TEST_ERROR;
    if (H5Pset_attr_phase_change(gcpl, 0, 0) < 0)
        TEST_ERROR;
    if ((group = H5Gcreate2(file, "group", H5P_DEFAULT, gcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((space = H5Screate(H5S_SCALAR)) < 0)
        TEST_ERROR;
    for (unsigned i = 0; i < nrecords; i++) {
        snprintf(name, sizeof(name), attributes ? "attr%02u" : "link%02u", i);
        if (attributes) {
            if ((attr = H5Acreate2(group, name, H5T_NATIVE_INT, space, H5P_DEFAULT, H5P_DEFAULT)) < 0)
                TEST_ERROR;
            if (H5Aclose(attr) < 0)
                TEST_ERROR;
            attr = H5I_INVALID_HID;
        }
        else if (H5Lcreate_soft("/target", group, name, H5P_DEFAULT, H5P_DEFAULT) < 0)
            TEST_ERROR;
    }

    /* Flush metadata so cached B-tree headers are clean before fabricating counts in memory. */
    if (H5Fflush(file, H5F_SCOPE_LOCAL) < 0)
        TEST_ERROR;

    if (H5CX_push(&api_ctx) < 0)
        TEST_ERROR;
    pushed = true;
    if (NULL == (grp = (H5G_t *)H5VL_object_verify(group, H5I_GROUP)))
        TEST_ERROR;
    oloc = H5G_oloc(grp);
    H5AC_tag(oloc->addr, NULL);
    if (attributes) {
        if (NULL == H5O_msg_read(oloc, H5O_AINFO_ID, &ainfo))
            TEST_ERROR;
        if (NULL == (bt2 = H5B2_open(oloc->file, ainfo.name_bt2_addr, NULL)))
            TEST_ERROR;
    }
    else {
        if (H5G__obj_get_linfo(oloc, &linfo) <= 0)
            TEST_ERROR;
        if (dense && NULL == (bt2 = H5B2_open(oloc->file, linfo.name_bt2_addr, NULL)))
            TEST_ERROR;
    }
    if (bt2) {
        saved_count      = bt2->hdr->root.all_nrec;
        saved_node_count = bt2->hdr->root.node_nrec;
    }

    /* Also exercise an empty tree with a nonzero total count: no records
     * are copied, but malformed metadata must still fail without leaking.
     */
    for (unsigned empty = 0; empty < (bt2 ? 2u : 1u); empty++) {
        unsigned actual = empty ? 0 : nrecords;

        if (bt2)
            bt2->hdr->root.node_nrec = empty ? 0 : (uint16_t)saved_node_count;
        for (size_t i = 0; i < sizeof(counts) / sizeof(counts[0]); i++) {
            if (bt2)
                bt2->hdr->root.all_nrec = counts[i];
            if (!attributes)
                linfo.nlinks = counts[i];
            seen = 0;
            if (H5Eclear2(H5E_DEFAULT) < 0)
                TEST_ERROR;
            H5E_BEGIN_TRY
            {
                if (attributes)
                    status = H5A__dense_build_table(oloc->file, &ainfo, H5_INDEX_NAME, H5_ITER_INC, &atable);
                else if (dense)
                    status = H5G__dense_build_table(oloc->file, &linfo, H5_INDEX_NAME, H5_ITER_INC, &ltable);
                else
                    status = H5G__compact_iterate(oloc, &linfo, H5_INDEX_NAME, H5_ITER_INC, 0, NULL,
                                                  check_link, &seen);
            }
            H5E_END_TRY
            if (counts[i] != actual) {
                if (status >= 0 || !error_stack_has_msg(expected_err) || atable.attrs || ltable.lnks ||
                    seen || atable.num_attrs || atable.max_attrs || ltable.nlinks)
                    TEST_ERROR;
                if (H5Eclear2(H5E_DEFAULT) < 0)
                    TEST_ERROR;
            }
            else {
                if (status < 0)
                    TEST_ERROR;
                if (attributes) {
                    if (atable.num_attrs != actual || atable.max_attrs != expected_attr_capacity(actual))
                        TEST_ERROR;
                    for (unsigned j = 0; j < actual; j++) {
                        snprintf(name, sizeof(name), "attr%02u", j);
                        if (strcmp(atable.attrs[j]->shared->name, name))
                            TEST_ERROR;
                    }
                    if (H5A__attr_release_table(&atable) < 0)
                        TEST_ERROR;
                }
                else if (dense) {
                    if (ltable.nlinks != actual)
                        TEST_ERROR;
                    for (unsigned j = 0; j < actual; j++)
                        if (check_link(&ltable.lnks[j], &seen) < 0)
                            TEST_ERROR;
                    if (H5G__link_release_table(&ltable) < 0)
                        TEST_ERROR;
                }
                else if (seen != actual)
                    TEST_ERROR;
            }
        }
    }

    if (bt2) {
        H5B2_t *tmp_bt2 = bt2;

        bt2                          = NULL;
        tmp_bt2->hdr->root.all_nrec  = saved_count;
        tmp_bt2->hdr->root.node_nrec = (uint16_t)saved_node_count;
        if (H5B2_close(tmp_bt2) < 0)
            TEST_ERROR;
    }
    if (H5CX_pop(false) < 0)
        TEST_ERROR;
    pushed = false;
    if (H5Sclose(space) < 0 || H5Pclose(gcpl) < 0 || H5Gclose(group) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5Eprint2(H5E_DEFAULT, stdout);
    H5E_BEGIN_TRY
    {
        if (bt2) {
            bt2->hdr->root.all_nrec  = saved_count;
            bt2->hdr->root.node_nrec = (uint16_t)saved_node_count;
            H5B2_close(bt2);
        }
        if (atable.attrs)
            H5A__attr_release_table(&atable);
        if (ltable.lnks)
            H5G__link_release_table(&ltable);
        if (pushed)
            H5CX_pop(false);
        H5Aclose(attr);
        H5Sclose(space);
        H5Pclose(gcpl);
        H5Gclose(group);
        H5Fclose(file);
    }
    H5E_END_TRY
    return 1;
}

static int
test_compact_attr_table(unsigned nrecords, hid_t fapl)
{
    hid_t            file = H5I_INVALID_HID, group = H5I_INVALID_HID;
    hid_t            gcpl = H5I_INVALID_HID, space = H5I_INVALID_HID, attr = H5I_INVALID_HID;
    H5G_t           *grp;
    H5O_loc_t       *oloc      = NULL;
    H5O_t           *oh        = NULL;
    H5A_attr_table_t atable    = {0, 0, NULL};
    H5CX_node_t      api_ctx   = {{0}, NULL};
    bool             pushed    = false;
    bool             is_native = false;
    char             filename[1024];
    char             name[32];
    char             title[96];

    snprintf(title, sizeof(title), "compact attribute tables (%u records)", nrecords);
    TESTING(title);

    if (NULL == h5_fixname(FILENAME[0], fapl, filename, sizeof(filename)))
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if (h5_using_native_vol(fapl, file, &is_native) < 0)
        TEST_ERROR;
    if (!is_native) {
        if (H5Fclose(file) < 0)
            TEST_ERROR;
        file = H5I_INVALID_HID;
        SKIPPED();
        puts("    Test requires a native terminal VOL connector");
        return 0;
    }

    if ((gcpl = H5Pcreate(H5P_GROUP_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_attr_phase_change(gcpl, nrecords + 1, 0) < 0)
        TEST_ERROR;
    if ((group = H5Gcreate2(file, "group", H5P_DEFAULT, gcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((space = H5Screate(H5S_SCALAR)) < 0)
        TEST_ERROR;
    for (unsigned i = 0; i < nrecords; i++) {
        snprintf(name, sizeof(name), "attr%02u", i);
        if ((attr = H5Acreate2(group, name, H5T_NATIVE_INT, space, H5P_DEFAULT, H5P_DEFAULT)) < 0)
            TEST_ERROR;
        if (H5Aclose(attr) < 0)
            TEST_ERROR;
        attr = H5I_INVALID_HID;
    }

    if (H5CX_push(&api_ctx) < 0)
        TEST_ERROR;
    pushed = true;
    if (NULL == (grp = (H5G_t *)H5VL_object_verify(group, H5I_GROUP)))
        TEST_ERROR;
    oloc = H5G_oloc(grp);
    H5AC_tag(oloc->addr, NULL);
    if (NULL == (oh = H5O_protect(oloc, H5AC__READ_ONLY_FLAG, false)))
        TEST_ERROR;
    if (H5A__compact_build_table(oloc->file, oh, H5_INDEX_NAME, H5_ITER_INC, &atable) < 0)
        TEST_ERROR;
    if (H5O_unprotect(oloc, oh, H5AC__NO_FLAGS_SET) < 0) {
        oh = NULL;
        TEST_ERROR;
    }
    oh = NULL;

    if (atable.num_attrs != nrecords || atable.max_attrs != expected_attr_capacity(nrecords))
        TEST_ERROR;
    for (unsigned j = 0; j < nrecords; j++) {
        snprintf(name, sizeof(name), "attr%02u", j);
        if (strcmp(atable.attrs[j]->shared->name, name))
            TEST_ERROR;
    }
    if (H5A__attr_release_table(&atable) < 0)
        TEST_ERROR;

    if (H5CX_pop(false) < 0)
        TEST_ERROR;
    pushed = false;
    if (H5Sclose(space) < 0 || H5Pclose(gcpl) < 0 || H5Gclose(group) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5Eprint2(H5E_DEFAULT, stdout);
    H5E_BEGIN_TRY
    {
        if (oh && oloc)
            H5O_unprotect(oloc, oh, H5AC__NO_FLAGS_SET);
        if (atable.attrs)
            H5A__attr_release_table(&atable);
        if (pushed)
            H5CX_pop(false);
        H5Aclose(attr);
        H5Sclose(space);
        H5Pclose(gcpl);
        H5Gclose(group);
        H5Fclose(file);
    }
    H5E_END_TRY
    return 1;
}

static int
test_link_append_capacity(void)
{
    H5G_link_table_t ltable   = {0, NULL};
    size_t           capacity = 0;
    H5O_link_t       lnk;
    char             name[32];
    char             target[] = "/target";
    herr_t           status;

    TESTING("link table growth in H5G__link_append_table");

    memset(&lnk, 0, sizeof(lnk));
    lnk.type        = H5L_TYPE_SOFT;
    lnk.cset        = H5F_DEFAULT_CSET;
    lnk.name        = name;
    lnk.u.soft.name = target;

    for (size_t i = 1; i <= H5G_LINK_TABLE_INIT_SIZE + 1; i++) {
        size_t expected =
            i <= H5G_LINK_TABLE_INIT_SIZE ? H5G_LINK_TABLE_INIT_SIZE : 2 * H5G_LINK_TABLE_INIT_SIZE;

        snprintf(name, sizeof(name), "link%02zu", i);
        if (H5G__link_append_table(&ltable, &capacity, &lnk) < 0)
            TEST_ERROR;
        if (ltable.nlinks != i || capacity != expected)
            TEST_ERROR;
    }
    if (H5G__link_release_table(&ltable) < 0)
        TEST_ERROR;
    if (ltable.lnks != NULL || ltable.nlinks != 0)
        TEST_ERROR;

    /* Verify overflow rejection releases the temporary link copy cleanly. */
    capacity      = SIZE_MAX / sizeof(*ltable.lnks);
    ltable.nlinks = capacity;
    if (H5Eclear2(H5E_DEFAULT) < 0) {
        ltable.nlinks = 0;
        TEST_ERROR;
    }
    H5E_BEGIN_TRY
    {
        status = H5G__link_append_table(&ltable, &capacity, &lnk);
    }
    H5E_END_TRY
    if (status >= 0 || !error_stack_has_msg("link table is too large") || ltable.lnks != NULL ||
        ltable.nlinks != capacity) {
        ltable.nlinks = 0;
        TEST_ERROR;
    }
    ltable.nlinks = 0;
    if (H5Eclear2(H5E_DEFAULT) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5Eprint2(H5E_DEFAULT, stdout);
    H5E_BEGIN_TRY
    {
        if (ltable.lnks)
            H5G__link_release_table(&ltable);
    }
    H5E_END_TRY
    return 1;
}

int
main(void)
{
    hid_t fapl    = H5I_INVALID_HID;
    int   nerrors = 0;

    h5_test_init();
    fapl = h5_fileaccess();
    if (fapl < 0)
        return EXIT_FAILURE;

    nerrors += test_table_counts(false, false, 1, fapl);
    nerrors += test_table_counts(false, true, 1, fapl);
    nerrors += test_table_counts(true, true, 1, fapl);
    nerrors += test_table_counts(true, true, H5A_ATTR_TABLE_INIT_SIZE, fapl);
    nerrors += test_table_counts(true, true, H5A_ATTR_TABLE_INIT_SIZE + 1, fapl);
    nerrors += test_table_counts(false, false, NRECORDS, fapl);
    nerrors += test_table_counts(false, true, NRECORDS, fapl);
    nerrors += test_table_counts(true, true, NRECORDS, fapl);
    nerrors += test_compact_attr_table(0, fapl);
    nerrors += test_compact_attr_table(1, fapl);
    nerrors += test_compact_attr_table(H5A_ATTR_TABLE_INIT_SIZE, fapl);
    nerrors += test_compact_attr_table(H5A_ATTR_TABLE_INIT_SIZE + 1, fapl);
    nerrors += test_compact_attr_table(NRECORDS, fapl);
    nerrors += test_link_append_capacity();

    h5_cleanup(FILENAME, fapl);
    if (nerrors)
        return EXIT_FAILURE;
    return EXIT_SUCCESS;
}

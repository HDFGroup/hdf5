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
 * Purpose:     Generate an HDF5 file with groups whose dense link storage or
 *              dense attribute storage has a name index (a v2 B-tree) with a
 *              number of records in its header that differs from the number
 *              of records in its nodes.
 *
 *              The library checks the number of records of a node against
 *              its parent node when it loads the node. Each name index here
 *              has a depth of 2, and the second child of its root node is
 *              changed to be the first child once more, with another number
 *              of records. The node is then in the metadata cache when it is
 *              used the second time, and isn't checked again.
 *
 *              The file has four groups:
 *                  links_more  - name index of links has more records than its header
 *                  links_fewer - name index of links has fewer records than its header
 *                  attrs_more  - name index of attributes has more records than its header
 *                  attrs_fewer - name index of attributes has fewer records than its header
 */
#include "h5test.h"

#define TESTFILE "bad_dense_nrec.h5"

/* Enough links and attributes for a name index with a depth of 2 */
#define NLINKS 1300
#define NATTRS 700

/* Client IDs of the v2 B-trees for the name index of links and of attributes */
/* (H5B2_GRP_DENSE_NAME_ID and H5B2_ATTR_DENSE_NAME_ID in H5B2private.h) */
#define BT2_TYPE_LINK_NAME 5
#define BT2_TYPE_ATTR_NAME 8

static uint64_t
decode_uint(const uint8_t *p, size_t n)
{
    uint64_t v = 0;

    for (size_t i = 0; i < n; i++)
        v |= (uint64_t)p[i] << (8 * i);
    return v;
}

static void
encode_uint(uint8_t *p, size_t n, uint64_t v)
{
    for (size_t i = 0; i < n; i++)
        p[i] = (uint8_t)(v >> (8 * i));
}

/*-------------------------------------------------------------------------
 * Function:    patch_index
 *
 * Purpose:     Finds the v2 B-tree header with client ID 'type' that is
 *              number 'which' in the file (from 0), and changes the tree as
 *              described at the top of this file.
 *
 *              The second child of the root node gets a total number of
 *              records that is one less than that of the first child if
 *              'more' is true, and one more than that otherwise.
 *
 * Return:      0 on success, -1 on failure
 *-------------------------------------------------------------------------
 */
static int
patch_index(uint8_t *buf, size_t size, unsigned type, unsigned which, bool more)
{
    size_t   sizeof_addr = buf[9];  /* Size of addresses in the file (superblock version 2 or 3) */
    size_t   sizeof_size = buf[10]; /* Size of lengths in the file */
    size_t   hdr_len;               /* Size of the v2 B-tree header, without its checksum */
    size_t   hdr   = 0;             /* Offset of the v2 B-tree header */
    bool     found = false;
    size_t   rrec_size, nrec_size, all_nrec_size, ptr_size = 0, ptrs_off, chksum_off = 0;
    unsigned depth, root_nrec;
    uint64_t root_addr, total, node_nrec0, all_nrec0, all_nrec1, new_all_nrec1;
    uint8_t *root, *ptr0, *ptr1;

    /* v2 B-tree header: signature (4), version (1), client ID (1), node size (4), record size (2),
     * depth (2), split % (1), merge % (1), root node address, number of records in root node (2),
     * number of records in tree, checksum (4)
     */
    hdr_len = 16 + sizeof_addr + 2 + sizeof_size;
    for (size_t off = 0; off + hdr_len + 4 <= size; off++)
        if (memcmp(buf + off, "BTHD", 4) == 0 && buf[off + 4] == 0 && buf[off + 5] == type &&
            decode_uint(buf + off + hdr_len, 4) == H5_checksum_metadata(buf + off, hdr_len, 0)) {
            if (which == 0) {
                hdr   = off;
                found = true;
                break;
            }
            which--;
        }
    if (!found) {
        fprintf(stderr, "no v2 B-tree header for client ID %u\n", type);
        return -1;
    }

    rrec_size = (size_t)decode_uint(buf + hdr + 10, 2);
    depth     = (unsigned)decode_uint(buf + hdr + 12, 2);
    root_addr = decode_uint(buf + hdr + 16, sizeof_addr);
    root_nrec = (unsigned)decode_uint(buf + hdr + 16 + sizeof_addr, 2);
    total     = decode_uint(buf + hdr + 16 + sizeof_addr + 2, sizeof_size);
    if (depth != 2 || root_nrec < 1 || root_addr >= size) {
        fprintf(stderr, "v2 B-tree for client ID %u doesn't have a depth of 2\n", type);
        return -1;
    }

    /* Internal node: signature (4), version (1), client ID (1), records, node pointers, checksum (4)
     * Each node pointer has the address of a child node, the number of records in it, and the
     * number of records in it and below it. The size of the first number is one byte here, as
     * a leaf node of 512 bytes has fewer than 256 records. Find the size of the second number
     * with the checksum of the node.
     */
    root = buf + root_addr;
    if (memcmp(root, "BTIN", 4) != 0) {
        fprintf(stderr, "root node of v2 B-tree for client ID %u isn't an internal node\n", type);
        return -1;
    }
    nrec_size = 1;
    ptrs_off  = 6 + root_nrec * rrec_size;
    for (all_nrec_size = 1; all_nrec_size <= 8; all_nrec_size++) {
        ptr_size   = sizeof_addr + nrec_size + all_nrec_size;
        chksum_off = ptrs_off + (root_nrec + 1) * ptr_size;
        if (root_addr + chksum_off + 4 <= size &&
            decode_uint(root + chksum_off, 4) == H5_checksum_metadata(root, chksum_off, 0))
            break;
    }
    if (all_nrec_size > 8) {
        fprintf(stderr, "can't find the checksum of the root node of v2 B-tree for client ID %u\n", type);
        return -1;
    }

    ptr0       = root + ptrs_off;
    ptr1       = ptr0 + ptr_size;
    node_nrec0 = decode_uint(ptr0 + sizeof_addr, nrec_size);
    all_nrec0  = decode_uint(ptr0 + sizeof_addr + nrec_size, all_nrec_size);
    all_nrec1  = decode_uint(ptr1 + sizeof_addr + nrec_size, all_nrec_size);

    /* Make the second child the same node as the first child, with another number of records */
    new_all_nrec1 = more ? all_nrec0 - 1 : all_nrec0 + 1;
    memcpy(ptr1, ptr0, sizeof_addr);
    encode_uint(ptr1 + sizeof_addr, nrec_size, node_nrec0);
    encode_uint(ptr1 + sizeof_addr + nrec_size, all_nrec_size, new_all_nrec1);
    encode_uint(root + chksum_off, 4, H5_checksum_metadata(root, chksum_off, 0));

    /* Keep the number of records in the header the sum of the numbers in the root node */
    total = total - all_nrec1 + new_all_nrec1;
    encode_uint(buf + hdr + 16 + sizeof_addr + 2, sizeof_size, total);
    encode_uint(buf + hdr + hdr_len, 4, H5_checksum_metadata(buf + hdr, hdr_len, 0));

    printf("client ID %u, v2 B-tree header at %zu: %llu records in header, %llu records in nodes\n", type,
           hdr, (unsigned long long)total, (unsigned long long)(total - new_all_nrec1 + all_nrec0));

    return 0;
}

/*-------------------------------------------------------------------------
 * Function:    main
 *
 * Return:      EXIT_SUCCESS/EXIT_FAILURE
 *-------------------------------------------------------------------------
 */
int
main(void)
{
    const char *names[4] = {"links_more", "links_fewer", "attrs_more", "attrs_fewer"};
    hid_t       fid = H5I_INVALID_HID, fapl = H5I_INVALID_HID, gid = H5I_INVALID_HID;
    hid_t       sid = H5I_INVALID_HID, aid = H5I_INVALID_HID;
    char        name[16];
    FILE       *fp  = NULL;
    uint8_t    *buf = NULL;
    long        size;
    int         ret;

    /* Dense attribute storage needs the 1.8 file format */
    if ((fapl = H5Pcreate(H5P_FILE_ACCESS)) < 0)
        FAIL_STACK_ERROR;
    if (H5Pset_libver_bounds(fapl, H5F_LIBVER_V18, H5F_LIBVER_V18) < 0)
        FAIL_STACK_ERROR;
    if ((fid = H5Fcreate(TESTFILE, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        FAIL_STACK_ERROR;
    if ((sid = H5Screate(H5S_SCALAR)) < 0)
        FAIL_STACK_ERROR;

    /* The groups, in the order that patch_index() is used for them below */
    for (unsigned u = 0; u < 4; u++) {
        if ((gid = H5Gcreate2(fid, names[u], H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT)) < 0)
            FAIL_STACK_ERROR;
        if (u < 2)
            for (unsigned v = 0; v < NLINKS; v++) {
                snprintf(name, sizeof(name), "l%04u", v);
                if (H5Lcreate_soft("/", gid, name, H5P_DEFAULT, H5P_DEFAULT) < 0)
                    FAIL_STACK_ERROR;
            }
        else
            for (unsigned v = 0; v < NATTRS; v++) {
                snprintf(name, sizeof(name), "a%04u", v);
                if ((aid = H5Acreate2(gid, name, H5T_STD_U8LE, sid, H5P_DEFAULT, H5P_DEFAULT)) < 0)
                    FAIL_STACK_ERROR;
                if (H5Aclose(aid) < 0)
                    FAIL_STACK_ERROR;
            }
        if (H5Gclose(gid) < 0)
            FAIL_STACK_ERROR;
    }

    if (H5Sclose(sid) < 0)
        FAIL_STACK_ERROR;
    if (H5Fclose(fid) < 0)
        FAIL_STACK_ERROR;
    if (H5Pclose(fapl) < 0)
        FAIL_STACK_ERROR;

    /* Read the file */
    if (NULL == (fp = fopen(TESTFILE, "rb")))
        TEST_ERROR;
    if (fseek(fp, 0, SEEK_END) < 0 || (size = ftell(fp)) < 0 || fseek(fp, 0, SEEK_SET) < 0)
        TEST_ERROR;
    if (NULL == (buf = (uint8_t *)malloc((size_t)size)))
        TEST_ERROR;
    if (fread(buf, 1, (size_t)size, fp) != (size_t)size)
        TEST_ERROR;
    fclose(fp);
    fp = NULL;

    /* Change the name indices */
    /* (a superblock of version 2 or 3 has the sizes of addresses and lengths after its version) */
    if (size < 12 || memcmp(buf, H5F_SIGNATURE, H5F_SIGNATURE_LEN) != 0 || buf[8] < 2)
        TEST_ERROR;
    if (patch_index(buf, (size_t)size, BT2_TYPE_LINK_NAME, 0, true) < 0)
        TEST_ERROR;
    if (patch_index(buf, (size_t)size, BT2_TYPE_LINK_NAME, 1, false) < 0)
        TEST_ERROR;
    if (patch_index(buf, (size_t)size, BT2_TYPE_ATTR_NAME, 0, true) < 0)
        TEST_ERROR;
    if (patch_index(buf, (size_t)size, BT2_TYPE_ATTR_NAME, 1, false) < 0)
        TEST_ERROR;

    /* Write the file */
    if (NULL == (fp = fopen(TESTFILE, "wb")))
        TEST_ERROR;
    if (fwrite(buf, 1, (size_t)size, fp) != (size_t)size)
        TEST_ERROR;
    /* (the stream is closed even if fclose() fails, don't close it again) */
    ret = fclose(fp);
    fp  = NULL;
    if (ret != 0)
        TEST_ERROR;
    free(buf);

    return EXIT_SUCCESS;

error:
    H5E_BEGIN_TRY
    {
        H5Aclose(aid);
        H5Gclose(gid);
        H5Sclose(sid);
        H5Fclose(fid);
        H5Pclose(fapl);
    }
    H5E_END_TRY
    if (fp)
        fclose(fp);
    free(buf);

    return EXIT_FAILURE;
}

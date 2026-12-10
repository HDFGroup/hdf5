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

/*****************************************************************************
   FILE
   tproplist.cpp - HDF5 C++ testing the property list classes: generic
                   property lists and the file access, dataset creation,
                   dataset access, dataset transfer, link and object
                   creation property lists

 ***************************************************************************/
#include <iostream>
using std::cerr;
using std::endl;

#include <cstring>
#include <string>
#include "H5Cpp.h" // C++ API header file
using namespace H5;

#include "h5test.h"
#include "h5cpputil.h" // C++ utilility header file

static const H5std_string FILE_PLIST("tproplist.h5");
static const H5std_string FILE_FAMILY("tproplist_fam%05d.h5");
static const H5std_string FILE_SPLIT("tproplist_split");

/* A PropList that holds a property list class id, which the PropList
 * constructors do not allow */
class ClassPropList : public PropList {
  public:
    void
    wrapClass(hid_t class_id)
    {
        p_setId(class_id);
    }
};

/*-------------------------------------------------------------------------
 * Function:    test_generic_plist
 *
 * Purpose      Test the generic property list functions of PropList on
 *              a user-defined property list class.
 *-------------------------------------------------------------------------
 */
static void
test_generic_plist()
{
    SUBTEST("PropList generic properties");

    hid_t cls_id = H5I_INVALID_HID;
    try {
        int         int_def    = 10;
        char        str_def[8] = "abcdefg";
        const char *INT_PROP   = "int_prop";
        const char *STR_PROP   = "str_prop";
        const char *INT2_PROP  = "int2_prop";

        // Create a property list class derived from the root class and
        // register properties with it
        cls_id = H5Pcreate_class(H5P_ROOT, "tproplist_class", NULL, NULL, NULL, NULL, NULL, NULL);
        CHECK(cls_id, H5I_INVALID_HID, "H5Pcreate_class", __LINE__, __FILE__);
        if (H5Pregister2(cls_id, INT_PROP, sizeof(int), &int_def, NULL, NULL, NULL, NULL, NULL, NULL, NULL) <
            0)
            throw InvalidActionException("H5Pregister2", "failed to register int_prop");
        if (H5Pregister2(cls_id, INT2_PROP, sizeof(int), &int_def, NULL, NULL, NULL, NULL, NULL, NULL, NULL) <
            0)
            throw InvalidActionException("H5Pregister2", "failed to register int2_prop");
        if (H5Pregister2(cls_id, STR_PROP, sizeof(str_def), str_def, NULL, NULL, NULL, NULL, NULL, NULL,
                         NULL) < 0)
            throw InvalidActionException("H5Pregister2", "failed to register str_prop");

        // Wrap the class id itself; PropList(hid_t) would create a list from it
        ClassPropList cls;
        cls.wrapClass(cls_id);
        cls_id = H5I_INVALID_HID; // now owned by cls
        verify_val(cls.getClassName(), H5std_string("tproplist_class"), "PropList::getClassName", __LINE__,
                   __FILE__);

        // Create two property lists of the class
        PropList plist(cls.getId());
        PropList plist2(cls.getId());

        // The class of the list and the parent of the class.
        // getClassParent() returns a list created from the parent class.
        hid_t list_cls = plist.getClass();
        CHECK(list_cls, H5I_INVALID_HID, "PropList::getClass", __LINE__, __FILE__);
        if (H5Pclose_class(list_cls) < 0)
            throw InvalidActionException("H5Pclose_class", "failed");
        PropList parent = cls.getClassParent();
        verify_val(parent.getNumProps(), static_cast<size_t>(0), "PropList::getClassParent", __LINE__,
                   __FILE__);

        verify_val(plist.isAClass(cls), true, "PropList::isAClass", __LINE__, __FILE__);
        verify_val(plist.getNumProps(), static_cast<size_t>(3), "PropList::getNumProps", __LINE__, __FILE__);
        verify_val(plist.propExist(INT_PROP), true, "PropList::propExist", __LINE__, __FILE__);
        verify_val(plist.propExist(H5std_string("no_such_prop")), false, "PropList::propExist", __LINE__,
                   __FILE__);
        verify_val(plist.getPropSize(INT_PROP), sizeof(int), "PropList::getPropSize", __LINE__, __FILE__);
        verify_val(plist.getPropSize(H5std_string(STR_PROP)), sizeof(str_def), "PropList::getPropSize",
                   __LINE__, __FILE__);

        // Set and get the integer property through each overload
        int ival = 42;
        plist.setProperty(INT_PROP, &ival);
        int iget = 0;
        plist.getProperty(INT_PROP, &iget);
        verify_val(iget, 42, "PropList::getProperty", __LINE__, __FILE__);

        ival = 43;
        plist.setProperty(INT_PROP, static_cast<const void *>(&ival));
        plist.getProperty(H5std_string(INT_PROP), &iget);
        verify_val(iget, 43, "PropList::getProperty", __LINE__, __FILE__);

        ival = 44;
        plist.setProperty(H5std_string(INT_PROP), &ival);
        plist.getProperty(INT_PROP, &iget);
        verify_val(iget, 44, "PropList::setProperty", __LINE__, __FILE__);

        ival = 45;
        plist.setProperty(H5std_string(INT_PROP), static_cast<const void *>(&ival));
        plist.getProperty(INT_PROP, &iget);
        verify_val(iget, 45, "PropList::setProperty", __LINE__, __FILE__);

        // Set and get the string property through each overload
        plist.setProperty(STR_PROP, "1234567");
        verify_val(plist.getProperty(STR_PROP), H5std_string("1234567"), "PropList::getProperty", __LINE__,
                   __FILE__);

        H5std_string str_val("ABCDEFG");
        plist.setProperty(STR_PROP, str_val);
        verify_val(plist.getProperty(H5std_string(STR_PROP)), str_val, "PropList::getProperty", __LINE__,
                   __FILE__);

        const H5std_string cstr_val("HIJKLMN");
        plist.setProperty(STR_PROP, cstr_val);
        verify_val(plist.getProperty(STR_PROP), cstr_val, "PropList::setProperty", __LINE__, __FILE__);

        H5std_string str_val2("OPQRSTU");
        plist.setProperty(H5std_string(STR_PROP), str_val2);
        verify_val(plist.getProperty(STR_PROP), str_val2, "PropList::setProperty", __LINE__, __FILE__);

        const H5std_string cstr_val2("VWXYZab");
        plist.setProperty(H5std_string(STR_PROP), cstr_val2);
        verify_val(plist.getProperty(STR_PROP), cstr_val2, "PropList::setProperty", __LINE__, __FILE__);

        // Equality with a different list and with a copy of the same list
        verify_val(plist == plist2, false, "PropList::operator==", __LINE__, __FILE__);
        PropList plist_copy(plist.getId());
        verify_val(plist == plist_copy, true, "PropList::operator==", __LINE__, __FILE__);

        // Copy properties into the 2nd list
        plist.copyProp(plist2, INT_PROP);
        plist.copyProp(plist2, H5std_string(STR_PROP));
        plist2.getProperty(INT_PROP, &iget);
        verify_val(iget, 45, "PropList::copyProp", __LINE__, __FILE__);
        verify_val(plist2.getProperty(STR_PROP), cstr_val2, "PropList::copyProp", __LINE__, __FILE__);

        // The deprecated three-list forms copy from src to dest
        ival = 7;
        plist.setProperty(INT2_PROP, &ival);
        PropList unused;
        unused.copyProp(plist2, plist, INT2_PROP);
        plist2.getProperty(INT2_PROP, &iget);
        verify_val(iget, 7, "PropList::copyProp", __LINE__, __FILE__);
        ival = 8;
        plist.setProperty(INT2_PROP, &ival);
        unused.copyProp(plist2, plist, H5std_string(INT2_PROP));
        plist2.getProperty(INT2_PROP, &iget);
        verify_val(iget, 8, "PropList::copyProp", __LINE__, __FILE__);

        // Remove properties
        plist.removeProp(INT_PROP);
        plist.removeProp(H5std_string(STR_PROP));
        verify_val(plist.getNumProps(), static_cast<size_t>(1), "PropList::removeProp", __LINE__, __FILE__);

        // Getting a property that no longer exists must fail
        try {
            plist.getProperty(INT_PROP, &iget);
            throw InvalidActionException("PropList::getProperty", "removed property was found");
        }
        catch (PropListIException &) {
            // expected
        }

        plist.close();
        plist2.close();
        cls.closeClass();

        PASSED();
    }
    catch (Exception &E) {
        if (cls_id != H5I_INVALID_HID)
            H5Pclose_class(cls_id);
        issue_fail_msg("test_generic_plist()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_file_access_plist
 *
 * Purpose      Test the FileAccPropList set/get functions.
 *-------------------------------------------------------------------------
 */
static void
test_file_access_plist()
{
    SUBTEST("FileAccPropList set/get functions");

    try {
        FileAccPropList fapl;

        // Drivers
        fapl.setStdio();
        verify_val(fapl.getDriver(), H5FD_STDIO, "FileAccPropList::setStdio", __LINE__, __FILE__);
        fapl.setSec2();
        verify_val(fapl.getDriver(), H5FD_SEC2, "FileAccPropList::setSec2", __LINE__, __FILE__);
        fapl.setDriver(H5FD_SEC2, NULL);
        verify_val(fapl.getDriver(), H5FD_SEC2, "FileAccPropList::setDriver", __LINE__, __FILE__);

        fapl.setCore(4096, false);
        size_t increment     = 0;
        bool   backing_store = true;
        fapl.getCore(increment, backing_store);
        verify_val(increment, static_cast<size_t>(4096), "FileAccPropList::getCore", __LINE__, __FILE__);
        verify_val(backing_store, false, "FileAccPropList::getCore", __LINE__, __FILE__);

        fapl.setLog("tproplist.log", H5FD_LOG_LOC_IO, 0);
        fapl.setLog(H5std_string("tproplist.log"), H5FD_LOG_ALL, 0);

        // Family driver: member size and member property list
        FileAccPropList memb_fapl;
        fapl.setFamily(1024 * 1024, memb_fapl);
        hsize_t         memb_size = 0;
        FileAccPropList memb_out;
        fapl.getFamily(memb_size, memb_out);
        verify_val(memb_size, static_cast<hsize_t>(1024 * 1024), "FileAccPropList::getFamily", __LINE__,
                   __FILE__);
        FileAccPropList memb_out2 = fapl.getFamily(memb_size);
        verify_val(memb_size, static_cast<hsize_t>(1024 * 1024), "FileAccPropList::getFamily", __LINE__,
                   __FILE__);
        fapl.setFamilyOffset(0);
        verify_val(fapl.getFamilyOffset(), static_cast<hsize_t>(0), "FileAccPropList::getFamilyOffset",
                   __LINE__, __FILE__);

        // Split (multi) driver
        FileAccPropList meta_fapl, raw_fapl;
        fapl.setSplit(meta_fapl, raw_fapl, static_cast<const char *>(".m"), static_cast<const char *>(".r"));
        fapl.setSplit(meta_fapl, raw_fapl, H5std_string(".meta"), H5std_string(".raw"));
        fapl.setMultiType(H5FD_MEM_SUPER);
        verify_val(static_cast<int>(fapl.getMultiType()), static_cast<int>(H5FD_MEM_SUPER),
                   "FileAccPropList::getMultiType", __LINE__, __FILE__);

        // Buffers, alignment and caches
        fapl.setSieveBufSize(128 * 1024);
        verify_val(fapl.getSieveBufSize(), static_cast<size_t>(128 * 1024),
                   "FileAccPropList::getSieveBufSize", __LINE__, __FILE__);
        hsize_t block_size = 4096;
        fapl.setMetaBlockSize(block_size);
        verify_val(fapl.getMetaBlockSize(), static_cast<hsize_t>(4096), "FileAccPropList::getMetaBlockSize",
                   __LINE__, __FILE__);
        fapl.setAlignment(16, 64);
        hsize_t threshold = 0, alignment = 0;
        fapl.getAlignment(threshold, alignment);
        verify_val(threshold, static_cast<hsize_t>(16), "FileAccPropList::getAlignment", __LINE__, __FILE__);
        verify_val(alignment, static_cast<hsize_t>(64), "FileAccPropList::getAlignment", __LINE__, __FILE__);

        fapl.setCache(0, 101, 2 * 1024 * 1024, 0.5);
        int    mdc_nelmts  = 0;
        size_t rdcc_nelmts = 0, rdcc_nbytes = 0;
        double rdcc_w0 = 0.0;
        fapl.getCache(mdc_nelmts, rdcc_nelmts, rdcc_nbytes, rdcc_w0);
        verify_val(rdcc_nelmts, static_cast<size_t>(101), "FileAccPropList::getCache", __LINE__, __FILE__);
        verify_val(rdcc_nbytes, static_cast<size_t>(2 * 1024 * 1024), "FileAccPropList::getCache", __LINE__,
                   __FILE__);

        // Close degree, references, locking and format bounds
        fapl.setFcloseDegree(H5F_CLOSE_STRONG);
        verify_val(static_cast<int>(fapl.getFcloseDegree()), static_cast<int>(H5F_CLOSE_STRONG),
                   "FileAccPropList::getFcloseDegree", __LINE__, __FILE__);
        fapl.setGcReferences(1);
        verify_val(fapl.getGcReferences(), 1U, "FileAccPropList::getGcReferences", __LINE__, __FILE__);
        fapl.setFileLocking(false, true);
        bool use_locking = true, ignore_disabled = false;
        fapl.getFileLocking(use_locking, ignore_disabled);
        verify_val(use_locking, false, "FileAccPropList::getFileLocking", __LINE__, __FILE__);
        verify_val(ignore_disabled, true, "FileAccPropList::getFileLocking", __LINE__, __FILE__);
        fapl.setLibverBounds(H5F_LIBVER_V18, H5F_LIBVER_LATEST);
        H5F_libver_t low = H5F_LIBVER_EARLIEST, high = H5F_LIBVER_EARLIEST;
        fapl.getLibverBounds(low, high);
        verify_val(static_cast<int>(low), static_cast<int>(H5F_LIBVER_V18),
                   "FileAccPropList::getLibverBounds", __LINE__, __FILE__);
        verify_val(static_cast<int>(high), static_cast<int>(H5F_LIBVER_LATEST),
                   "FileAccPropList::getLibverBounds", __LINE__, __FILE__);

        // A family file created and reopened with the property list
        FileAccPropList fam_fapl;
        fam_fapl.setFamily(1024, FileAccPropList::DEFAULT);
        {
            H5File          file(FILE_FAMILY, H5F_ACC_TRUNC, FileCreatPropList::DEFAULT, fam_fapl);
            void           *handle = NULL;
            FileAccPropList offset_fapl;
            offset_fapl.copy(fam_fapl);
            offset_fapl.setFamilyOffset(0);
            file.getVFDHandle(offset_fapl, &handle);
            CHECK(handle, static_cast<void *>(NULL), "H5File::getVFDHandle", __LINE__, __FILE__);
        }

        // A split file created through the property list
        FileAccPropList split_fapl;
        split_fapl.setSplit(FileAccPropList::DEFAULT, FileAccPropList::DEFAULT,
                            static_cast<const char *>(".meta"), static_cast<const char *>(".raw"));
        {
            H5File          file(FILE_SPLIT, H5F_ACC_TRUNC, FileCreatPropList::DEFAULT, split_fapl);
            FileAccPropList multi_fapl;
            multi_fapl.copy(split_fapl);
            multi_fapl.setMultiType(H5FD_MEM_DRAW);
            void *handle = NULL;
            file.getVFDHandle(multi_fapl, &handle);
            CHECK(handle, static_cast<void *>(NULL), "H5File::getVFDHandle", __LINE__, __FILE__);
        }

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_file_access_plist()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_dset_create_plist
 *
 * Purpose      Test the DSetCreatPropList set/get functions.
 *-------------------------------------------------------------------------
 */
static void
test_dset_create_plist()
{
    SUBTEST("DSetCreatPropList set/get functions");

    try {
        DSetCreatPropList dcpl;

        // Chunking
        hsize_t chunk[2] = {4, 8};
        dcpl.setChunk(2, chunk);
        hsize_t chunk_out[2] = {0, 0};
        verify_val(dcpl.getChunk(2, chunk_out), 2, "DSetCreatPropList::getChunk", __LINE__, __FILE__);
        verify_val(chunk_out[1], static_cast<hsize_t>(8), "DSetCreatPropList::getChunk", __LINE__, __FILE__);

        // Filters
        dcpl.setShuffle();
        dcpl.setFletcher32();
        dcpl.setNbit();
        verify_val(dcpl.getNfilters(), 3, "DSetCreatPropList::getNfilters", __LINE__, __FILE__);
        verify_val(dcpl.allFiltersAvail(), true, "DSetCreatPropList::allFiltersAvail", __LINE__, __FILE__);

        unsigned int flags      = 0;
        size_t       cd_nelmts  = 4;
        unsigned int cd_vals[4] = {0, 0, 0, 0};
        char         name[64];
        unsigned int config = 0;
        H5Z_filter_t id     = dcpl.getFilter(0, flags, cd_nelmts, cd_vals, sizeof(name), name, config);
        verify_val(static_cast<int>(id), static_cast<int>(H5Z_FILTER_SHUFFLE), "DSetCreatPropList::getFilter",
                   __LINE__, __FILE__);

        cd_nelmts = 4;
        dcpl.getFilterById(H5Z_FILTER_FLETCHER32, flags, cd_nelmts, cd_vals, sizeof(name), name, config);
        verify_val(H5std_string(name), H5std_string("fletcher32"), "DSetCreatPropList::getFilterById",
                   __LINE__, __FILE__);

        dcpl.modifyFilter(H5Z_FILTER_SHUFFLE, H5Z_FLAG_OPTIONAL, 0, NULL);
        cd_nelmts = 4;
        dcpl.getFilterById(H5Z_FILTER_SHUFFLE, flags, cd_nelmts, cd_vals, sizeof(name), name, config);
        verify_val(flags & H5Z_FLAG_OPTIONAL, static_cast<unsigned>(H5Z_FLAG_OPTIONAL),
                   "DSetCreatPropList::modifyFilter", __LINE__, __FILE__);

        dcpl.removeFilter(H5Z_FILTER_NBIT);
        verify_val(dcpl.getNfilters(), 2, "DSetCreatPropList::removeFilter", __LINE__, __FILE__);
        dcpl.removeFilter(H5Z_FILTER_ALL);
        verify_val(dcpl.getNfilters(), 0, "DSetCreatPropList::removeFilter", __LINE__, __FILE__);

#ifdef H5_HAVE_FILTER_SZIP
        // Szip, only when the encoder is available
        if (h5_szip_can_encode() == 1) {
            dcpl.setSzip(H5_SZIP_NN_OPTION_MASK, 8);
            verify_val(dcpl.getNfilters(), 1, "DSetCreatPropList::setSzip", __LINE__, __FILE__);
            dcpl.removeFilter(H5Z_FILTER_SZIP);
        }
#endif

        // Allocation time, fill time and fill value
        dcpl.setAllocTime(H5D_ALLOC_TIME_EARLY);
        verify_val(static_cast<int>(dcpl.getAllocTime()), static_cast<int>(H5D_ALLOC_TIME_EARLY),
                   "DSetCreatPropList::getAllocTime", __LINE__, __FILE__);
        dcpl.setFillTime(H5D_FILL_TIME_NEVER);
        verify_val(static_cast<int>(dcpl.getFillTime()), static_cast<int>(H5D_FILL_TIME_NEVER),
                   "DSetCreatPropList::getFillTime", __LINE__, __FILE__);
        verify_val(static_cast<int>(dcpl.isFillValueDefined()), static_cast<int>(H5D_FILL_VALUE_DEFAULT),
                   "DSetCreatPropList::isFillValueDefined", __LINE__, __FILE__);
        int fill = -9;
        dcpl.setFillValue(PredType::NATIVE_INT, &fill);
        verify_val(static_cast<int>(dcpl.isFillValueDefined()), static_cast<int>(H5D_FILL_VALUE_USER_DEFINED),
                   "DSetCreatPropList::isFillValueDefined", __LINE__, __FILE__);
        int fill_out = 0;
        dcpl.getFillValue(PredType::NATIVE_INT, &fill_out);
        verify_val(fill_out, -9, "DSetCreatPropList::getFillValue", __LINE__, __FILE__);

        // External storage on a contiguous layout
        DSetCreatPropList ext_dcpl;
        ext_dcpl.setExternal("tproplist_ext1.raw", 0, 400);
        ext_dcpl.setExternal("tproplist_ext2.raw", 16, 400);
        verify_val(ext_dcpl.getExternalCount(), 2, "DSetCreatPropList::getExternalCount", __LINE__, __FILE__);
        char    ext_name[64];
        HDoff_t offset = 0;
        hsize_t size   = 0;
        ext_dcpl.getExternal(1, sizeof(ext_name), ext_name, offset, size);
        verify_val(H5std_string(ext_name), H5std_string("tproplist_ext2.raw"),
                   "DSetCreatPropList::getExternal", __LINE__, __FILE__);
        verify_val(offset, static_cast<HDoff_t>(16), "DSetCreatPropList::getExternal", __LINE__, __FILE__);
        verify_val(size, static_cast<hsize_t>(400), "DSetCreatPropList::getExternal", __LINE__, __FILE__);

        // Copy, and create from an existing id (which copies the list)
        DSetCreatPropList dcpl_copy(dcpl);
        DSetCreatPropList dcpl_id(dcpl.getId());
        verify_val(static_cast<int>(dcpl_id.getAllocTime()), static_cast<int>(H5D_ALLOC_TIME_EARLY),
                   "DSetCreatPropList(hid_t)", __LINE__, __FILE__);

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_dset_create_plist()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/* Conversion exception callback for the transfer property list test */
static H5T_conv_ret_t
conv_except_cb(H5T_conv_except_t, hid_t, hid_t, void *, void *, void *)
{
    return H5T_CONV_UNHANDLED;
}

/* Variable-length memory manager callbacks for the transfer property list test */
static void *
vlen_alloc_cb(size_t size, void *)
{
    return malloc(size);
}

static void
vlen_free_cb(void *mem, void *)
{
    free(mem);
}

/*-------------------------------------------------------------------------
 * Function:    test_dset_xfer_plist
 *
 * Purpose      Test the DSetMemXferPropList set/get functions.
 *-------------------------------------------------------------------------
 */
static void
test_dset_xfer_plist()
{
    SUBTEST("DSetMemXferPropList set/get functions");

    try {
        DSetMemXferPropList dxpl;

        // Type conversion buffer
        char tconv[256], bkg[256];
        dxpl.setBuffer(sizeof(tconv), tconv, bkg);
        void  *tconv_out = NULL, *bkg_out = NULL;
        size_t buf_size = dxpl.getBuffer(&tconv_out, &bkg_out);
        verify_val(buf_size, sizeof(tconv), "DSetMemXferPropList::getBuffer", __LINE__, __FILE__);
        verify_val(tconv_out, static_cast<void *>(tconv), "DSetMemXferPropList::getBuffer", __LINE__,
                   __FILE__);

        dxpl.setPreserve(true);
        verify_val(dxpl.getPreserve(), true, "DSetMemXferPropList::getPreserve", __LINE__, __FILE__);

        dxpl.setBtreeRatios(0.2, 0.5, 0.8);
        double left = 0, middle = 0, right = 0;
        dxpl.getBtreeRatios(left, middle, right);
        verify_val(middle, 0.5, "DSetMemXferPropList::getBtreeRatios", __LINE__, __FILE__);

        dxpl.setDataTransform(H5std_string("x+1"));
        verify_val(dxpl.getDataTransform(), H5std_string("x+1"), "DSetMemXferPropList::getDataTransform",
                   __LINE__, __FILE__);

        // Conversion exception callback
        int user_data = 5;
        dxpl.setTypeConvCB(conv_except_cb, &user_data);
        H5T_conv_except_func_t op      = NULL;
        void                  *op_data = NULL;
        dxpl.getTypeConvCB(&op, &op_data);
        verify_val(op_data, static_cast<void *>(&user_data), "DSetMemXferPropList::getTypeConvCB", __LINE__,
                   __FILE__);

        // VL memory manager, user-defined then reset to the default
        dxpl.setVlenMemManager(vlen_alloc_cb, NULL, vlen_free_cb, NULL);
        H5MM_allocate_t alloc_out  = NULL;
        H5MM_free_t     free_out   = NULL;
        void           *alloc_info = NULL, *free_info = NULL;
        dxpl.getVlenMemManager(alloc_out, &alloc_info, free_out, &free_info);
        if (alloc_out != vlen_alloc_cb || free_out != vlen_free_cb)
            throw InvalidActionException("DSetMemXferPropList::getVlenMemManager", "wrong callbacks");
        dxpl.setVlenMemManager();

        // H5Pset/get_small_data_block_size() take a file access property
        // list, so these always fail on a dataset transfer property list
        try {
            dxpl.setSmallDataBlockSize(1024);
            throw InvalidActionException("DSetMemXferPropList::setSmallDataBlockSize", "did not fail");
        }
        catch (PropListIException &) {
            // expected
        }
        try {
            (void)dxpl.getSmallDataBlockSize();
            throw InvalidActionException("DSetMemXferPropList::getSmallDataBlockSize", "did not fail");
        }
        catch (PropListIException &) {
            // expected
        }
        dxpl.setHyperVectorSize(512);
        verify_val(dxpl.getHyperVectorSize(), static_cast<size_t>(512),
                   "DSetMemXferPropList::getHyperVectorSize", __LINE__, __FILE__);
        dxpl.setEDCCheck(H5Z_DISABLE_EDC);
        verify_val(static_cast<int>(dxpl.getEDCCheck()), static_cast<int>(H5Z_DISABLE_EDC),
                   "DSetMemXferPropList::getEDCCheck", __LINE__, __FILE__);

        // Copy, and create from an existing id (which copies the list)
        DSetMemXferPropList dxpl_copy(dxpl);
        DSetMemXferPropList dxpl_id(dxpl.getId());
        verify_val(dxpl_id.getHyperVectorSize(), static_cast<size_t>(512), "DSetMemXferPropList(hid_t)",
                   __LINE__, __FILE__);

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_dset_xfer_plist()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_other_plists
 *
 * Purpose      Test the dataset access, link access, link creation,
 *              object creation and file creation property lists.
 *-------------------------------------------------------------------------
 */
static void
test_other_plists()
{
    SUBTEST("Dataset access, link, object and file creation property lists");

    try {
        // Dataset access
        DSetAccPropList dapl;
        dapl.setChunkCache(521, 1024 * 1024, 0.75);
        size_t nslots = 0, nbytes = 0;
        double w0 = 0;
        dapl.getChunkCache(nslots, nbytes, w0);
        verify_val(nslots, static_cast<size_t>(521), "DSetAccPropList::getChunkCache", __LINE__, __FILE__);
        DSetAccPropList dapl_id(dapl.getId());
        nbytes = 0;
        dapl_id.getChunkCache(nslots, nbytes, w0);
        verify_val(nbytes, static_cast<size_t>(1024 * 1024), "DSetAccPropList(hid_t)", __LINE__, __FILE__);

        // Link access
        LinkAccPropList lapl;
        lapl.setNumLinks(7);
        LinkAccPropList lapl_id(lapl.getId());
        verify_val(lapl_id.getNumLinks(), static_cast<size_t>(7), "LinkAccPropList(hid_t)", __LINE__,
                   __FILE__);

        // Link creation
        LinkCreatPropList lcpl;
        lcpl.setCharEncoding(H5T_CSET_UTF8);
        verify_val(static_cast<int>(lcpl.getCharEncoding()), static_cast<int>(H5T_CSET_UTF8),
                   "LinkCreatPropList::getCharEncoding", __LINE__, __FILE__);
        LinkCreatPropList lcpl_id(lcpl.getId());
        verify_val(static_cast<int>(lcpl_id.getCharEncoding()), static_cast<int>(H5T_CSET_UTF8),
                   "LinkCreatPropList(hid_t)", __LINE__, __FILE__);

        // Object creation
        ObjCreatPropList ocpl;
        ocpl.setAttrCrtOrder(H5P_CRT_ORDER_TRACKED);
        ObjCreatPropList ocpl_copy(ocpl);
        ObjCreatPropList ocpl_id(ocpl.getId());
        verify_val(ocpl_id.getAttrCrtOrder(), static_cast<unsigned>(H5P_CRT_ORDER_TRACKED),
                   "ObjCreatPropList(hid_t)", __LINE__, __FILE__);

#ifndef H5_NO_DEPRECATED_SYMBOLS
        // File creation: version information
        FileCreatPropList fcpl;
        unsigned          super = 99, freelist = 99, stab = 99, shhdr = 99;
        fcpl.getVersion(super, freelist, stab, shhdr);
        verify_val(super, 0U, "FileCreatPropList::getVersion", __LINE__, __FILE__);
#endif /* H5_NO_DEPRECATED_SYMBOLS */

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_other_plists()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_proplist
 *
 * Purpose      Main property list testing routine
 *-------------------------------------------------------------------------
 */
extern "C" void
test_proplist(void H5_ATTR_UNUSED *params)
{
    // Output message about test being performed
    MESSAGE(5, ("Testing Property Lists\n"));

    test_generic_plist();
    test_file_access_plist();
    test_dset_create_plist();
    test_dset_xfer_plist();
    test_other_plists();
}

/*-------------------------------------------------------------------------
 * Function:    cleanup_proplist
 *
 * Purpose      Cleanup temporary test files
 *-------------------------------------------------------------------------
 */
extern "C" void
cleanup_proplist(void H5_ATTR_UNUSED *params)
{
    if (GetTestCleanup()) {
        HDremove(FILE_PLIST.c_str());
        HDremove("tproplist.log");
        HDremove("tproplist_fam00000.h5");
        HDremove("tproplist_split.meta");
        HDremove("tproplist_split.raw");
        HDremove("tproplist_split-m.h5");
        HDremove("tproplist_split-r.h5");
    }
}

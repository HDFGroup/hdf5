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
   tmisc.cpp - HDF5 C++ testing of API functions not covered by the other
               test modules: exceptions, the library and identifier
               classes, file and location operations, the datatype classes,
               and dataset and dataspace functions

 ***************************************************************************/
#include <cstdio>
#include <cstring>
#include <iostream>
using std::cerr;
using std::endl;

#include <string>
#include "H5Cpp.h" // C++ API header file
using namespace H5;

#include "h5test.h"
#include "h5cpputil.h" // C++ utilility header file

static const H5std_string FILE_MISC("tmisc.h5");
static const H5std_string FILE_MISC_CHILD("tmisc_child.h5");

/*-------------------------------------------------------------------------
 * Function:    test_exceptions
 *
 * Purpose      Test the Exception classes and the error stack functions.
 *-------------------------------------------------------------------------
 */
static herr_t
count_errors_cb(unsigned, const H5E_error2_t *, void *client_data)
{
    (*static_cast<int *>(client_data))++;
    return 0;
}

static void
test_exceptions()
{
    SUBTEST("Exception classes and error stack functions");

    try {
        // Default constructors of every exception class
        Exception            e0;
        FileIException       e1;
        GroupIException      e2;
        DataSpaceIException  e3;
        DataTypeIException   e4;
        ObjHeaderIException  e5;
        PropListIException   e6;
        DataSetIException    e7;
        AttributeIException  e8;
        ReferenceException   e9;
        LibraryIException    e10;
        LocationException    e11;
        IdComponentException e12;
        verify_val(e0.getDetailMsg(), H5std_string(""), "Exception::getDetailMsg", __LINE__, __FILE__);

        // Exceptions constructed with a function name and message
        ObjHeaderIException  oh("oh_func", "oh_msg");
        DataSetIException    ds("ds_func", "ds_msg");
        LibraryIException    lib("lib_func", "lib_msg");
        IdComponentException idc("idc_func", "idc_msg");
        verify_val(oh.getFuncName(), H5std_string("oh_func"), "Exception::getFuncName", __LINE__, __FILE__);
        verify_val(H5std_string(ds.getCFuncName()), H5std_string("ds_func"), "Exception::getCFuncName",
                   __LINE__, __FILE__);
        verify_val(H5std_string(lib.getCDetailMsg()), H5std_string("lib_msg"), "Exception::getCDetailMsg",
                   __LINE__, __FILE__);
        verify_val(idc.getDetailMsg(), H5std_string("idc_msg"), "Exception::getDetailMsg", __LINE__,
                   __FILE__);

        // Major and minor error strings
        verify_val(e0.getMajorString(H5E_ARGS).empty(), false, "Exception::getMajorString", __LINE__,
                   __FILE__);
        verify_val(e0.getMinorString(H5E_BADVALUE).empty(), false, "Exception::getMinorString", __LINE__,
                   __FILE__);

        // Save and restore the automatic error printing
        H5E_auto2_t func        = NULL;
        void       *client_data = NULL;
        Exception::getAutoPrint(func, &client_data);
        Exception::setAutoPrint(func, client_data);

        // Push an error onto the stack with a failing C call, then walk,
        // print and clear it
        Exception::clearErrorStack();
        if (H5Iinc_ref(H5I_INVALID_HID) >= 0)
            throw InvalidActionException("H5Iinc_ref", "did not fail on an invalid id");
        int nerrors = 0;
        Exception::walkErrorStack(H5E_WALK_DOWNWARD, count_errors_cb, &nerrors);
        verify_val(nerrors > 0, true, "Exception::walkErrorStack", __LINE__, __FILE__);
        FILE *devnull = tmpfile();
        if (devnull) {
            Exception::printErrorStack(devnull);
            fclose(devnull);
        }
        Exception::clearErrorStack();
        nerrors = 0;
        Exception::walkErrorStack(H5E_WALK_UPWARD, count_errors_cb, &nerrors);
        verify_val(nerrors, 0, "Exception::clearErrorStack", __LINE__, __FILE__);

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_exceptions()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_library_and_ids
 *
 * Purpose      Test the H5Library and IdComponent functions.
 *-------------------------------------------------------------------------
 */
static void
test_library_and_ids()
{
    SUBTEST("H5Library and IdComponent functions");

    try {
        H5Library::open();
        H5Library::dontAtExit();
        unsigned majnum = 0, minnum = 0, relnum = 0;
        H5Library::getLibVersion(majnum, minnum, relnum);
        verify_val(majnum, static_cast<unsigned>(H5_VERS_MAJOR), "H5Library::getLibVersion", __LINE__,
                   __FILE__);
        H5Library::checkVersion(majnum, minnum, relnum);
        H5Library::garbageCollect();
        H5Library::setFreeListLimits(-1, -1, -1, -1, -1, -1);

        // Reference counts
        DataSpace space(H5S_SCALAR);
        int       count = space.getCounter();
        space.incRefCount();
        verify_val(space.getCounter(), count + 1, "IdComponent::incRefCount", __LINE__, __FILE__);
        space.decRefCount();
        verify_val(space.getCounter(space.getId()), count, "IdComponent::decRefCount", __LINE__, __FILE__);
        space.incRefCount(space.getId());
        space.decRefCount(space.getId());
        verify_val(space.getCounter(), count, "IdComponent::decRefCount", __LINE__, __FILE__);

        // Identifier types. Member counts are only available for
        // application-registered types.
        verify_val(static_cast<int>(space.getHDFObjType()), static_cast<int>(H5I_DATASPACE),
                   "IdComponent::getHDFObjType", __LINE__, __FILE__);
        H5I_type_t user_type = H5Iregister_type2(0, NULL);
        if (user_type == H5I_BADID)
            throw InvalidActionException("H5Iregister_type2", "failed");
        static int user_obj = 0;
        hid_t      user_id  = H5Iregister(user_type, &user_obj);
        verify_val(IdComponent::typeExists(user_type), true, "IdComponent::typeExists", __LINE__, __FILE__);
        verify_val(IdComponent::getNumMembers(user_type), static_cast<hsize_t>(1),
                   "IdComponent::getNumMembers", __LINE__, __FILE__);
        (void)H5Iremove_verify(user_id, user_type);
        if (H5Idestroy_type(user_type) < 0)
            throw InvalidActionException("H5Idestroy_type", "failed");

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_library_and_ids()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_file_and_location
 *
 * Purpose      Test the H5File and H5Location functions.
 *-------------------------------------------------------------------------
 */
#ifndef H5_NO_DEPRECATED_SYMBOLS
static herr_t
count_names_cb(hid_t, const char *, void *op_data)
{
    (*static_cast<int *>(op_data))++;
    return 0;
}
#endif /* H5_NO_DEPRECATED_SYMBOLS */

static void
count_attrs_cb(H5Object &, const H5std_string, void *op_data)
{
    (*static_cast<int *>(op_data))++;
}

static void
test_file_and_location()
{
    SUBTEST("H5File and H5Location functions");

    try {
        // File constructors
        H5File empty;
        H5File file(FILE_MISC.c_str(), H5F_ACC_TRUNC, FileAccPropList::DEFAULT);
        H5File file_copy(file);

        verify_val(H5File::isHdf5(FILE_MISC.c_str()), true, "H5File::isHdf5", __LINE__, __FILE__);
        verify_val(H5File::isHdf5(FILE_MISC), true, "H5File::isHdf5", __LINE__, __FILE__);
        verify_val(H5File::isAccessible(FILE_MISC.c_str()), true, "H5File::isAccessible", __LINE__, __FILE__);
        verify_val(H5File::isAccessible(FILE_MISC), true, "H5File::isAccessible", __LINE__, __FILE__);

        // Objects to work with
        Group     grp = file.createGroup("grp");
        Group     grp_copy(grp);
        hsize_t   dims[1] = {4};
        DataSpace space(1, dims);
        DataSet   dset = grp.createDataSet("dset", PredType::NATIVE_INT, space);
        verify_val(grp_copy.getLocId(), grp.getId(), "Group::getLocId", __LINE__, __FILE__);

        // Comments
        file.setComment("grp", "comment 1");
        file.setComment(H5std_string("grp"), H5std_string("comment 2"));
        grp.setComment("comment 3");
        grp.setComment(H5std_string("comment 4"));
        verify_val(file.getComment("grp"), H5std_string("comment 4"), "H5Location::setComment", __LINE__,
                   __FILE__);
        file.removeComment("grp");
        file.removeComment(H5std_string("grp"));
        verify_val(file.getComment("grp"), H5std_string(""), "H5Location::removeComment", __LINE__, __FILE__);

        // Links
        file.link(H5std_string("/grp/dset"), H5std_string("soft1"));
        file.link("grp/dset", grp, "hard1");
        file.link(H5std_string("grp/dset"), grp, H5std_string("hard2"));
        file.link(H5std_string("grp/dset"), H5L_SAME_LOC, H5std_string("hard3"));
        file.link(H5L_TYPE_SOFT, H5std_string("/grp"), H5std_string("soft2"));
        file.copyLink(H5std_string("hard3"), grp, H5std_string("hard4"));
        file.copyLink(H5std_string("hard3"), H5std_string("hard5"));
        file.move("hard5", "hard6");
        file.move(H5std_string("hard6"), H5std_string("hard7"));
        verify_val(file.getLinkval(H5std_string("soft1")), H5std_string("/grp/dset"),
                   "H5Location::getLinkval", __LINE__, __FILE__);

        // Object information
        H5O_native_info_t ninfo;
        file.getNativeObjinfo("grp", ninfo);
        file.getNativeObjinfo(H5std_string("grp"), ninfo);
        file.getNativeObjinfo("grp", H5_INDEX_NAME, H5_ITER_INC, 0, ninfo);
        file.getNativeObjinfo(H5std_string("grp"), H5_INDEX_NAME, H5_ITER_INC, 0, ninfo);
        H5O_info2_t oinfo;
        file.getObjinfo(H5std_string("grp"), oinfo);
        file.getObjinfo("grp", H5_INDEX_NAME, H5_ITER_INC, 0, oinfo);
        file.getObjinfo(H5std_string("grp"), H5_INDEX_NAME, H5_ITER_INC, 0, oinfo);
        verify_val(static_cast<int>(oinfo.type), static_cast<int>(H5O_TYPE_DATASET), "H5Location::getObjinfo",
                   __LINE__, __FILE__);
#ifndef H5_NO_DEPRECATED_SYMBOLS
        H5G_stat_t statbuf;
        file.getObjinfo(H5std_string("grp"), true, statbuf);
        file.getObjinfo("grp", statbuf);
        file.getObjinfo(H5std_string("grp"), statbuf);
        verify_val(static_cast<int>(statbuf.type), static_cast<int>(H5G_GROUP), "H5Location::getObjinfo",
                   __LINE__, __FILE__);

        // Group member access by index
        verify_val(grp.getNumObjs(), static_cast<hsize_t>(4), "H5Location::getNumObjs", __LINE__, __FILE__);
        char         name[32];
        H5std_string name_str;
        verify_val(grp.getObjnameByIdx(0, name, sizeof(name)) > 0, true, "H5Location::getObjnameByIdx",
                   __LINE__, __FILE__);
        verify_val(grp.getObjnameByIdx(0, name_str, sizeof(name)) > 0, true, "H5Location::getObjnameByIdx",
                   __LINE__, __FILE__);
        verify_val(name_str, H5std_string(name), "H5Location::getObjnameByIdx", __LINE__, __FILE__);
        verify_val(static_cast<int>(grp.getObjTypeByIdx(0)), static_cast<int>(H5G_DATASET),
                   "H5Location::getObjTypeByIdx", __LINE__, __FILE__);
        char type_name[32];
        grp.getObjTypeByIdx(0, type_name);
        H5std_string type_str;
        grp.getObjTypeByIdx(0, type_str);
        verify_val(type_str, H5std_string("dataset"), "H5Location::getObjTypeByIdx", __LINE__, __FILE__);

        // Group iteration
        int nnames = 0;
        file.iterateElems("grp", NULL, count_names_cb, &nnames);
        file.iterateElems(H5std_string("grp"), NULL, count_names_cb, &nnames);
        verify_val(nnames, 8, "H5Location::iterateElems", __LINE__, __FILE__);
#endif /* H5_NO_DEPRECATED_SYMBOLS */

        // Attribute iteration and an attribute opened from an id
        Attribute attr = dset.createAttribute("attr", PredType::NATIVE_INT, DataSpace(H5S_SCALAR));
        attr.close();
        int nattrs = 0;
        dset.iterateAttrs(count_attrs_cb, NULL, &nattrs);
        verify_val(nattrs, 1, "H5Object::iterateAttrs", __LINE__, __FILE__);
        hid_t     aid = H5Aopen(dset.getId(), "attr", H5P_DEFAULT);
        Attribute attr_id(aid); // adds a reference to aid
        H5Aclose(aid);
        verify_val(attr_id.getName(), H5std_string("attr"), "Attribute(hid_t)", __LINE__, __FILE__);

        // Object references: create them, store one in an attribute and
        // dereference it through the attribute
        hobj_ref_t ref_c, ref_s;
        file.reference(&ref_c, "grp/dset", H5R_OBJECT);
        file.reference(&ref_s, H5std_string("grp/dset"), H5R_OBJECT);
#ifndef H5_NO_DEPRECATED_SYMBOLS
        verify_val(static_cast<int>(file.getObjType(&ref_c, H5R_OBJECT)), static_cast<int>(H5G_DATASET),
                   "H5Location::getObjType", __LINE__, __FILE__);
#endif /* H5_NO_DEPRECATED_SYMBOLS */
        Attribute ref_attr =
            file.openGroup("/").createAttribute("ref", PredType::STD_REF_OBJ, DataSpace(H5S_SCALAR));
        ref_attr.write(PredType::STD_REF_OBJ, &ref_s);
        DataSet deref(ref_attr, &ref_s, H5R_OBJECT);
        verify_val(deref.getSpace().getSimpleExtentNpoints(), static_cast<hssize_t>(4),
                   "DataSet(Attribute, ref)", __LINE__, __FILE__);
        ref_attr.close();

        // Region references
        hdset_reg_ref_t reg_c, reg_s;
        hsize_t         start[1] = {1}, count[1] = {2};
        DataSpace       reg_space(1, dims);
        reg_space.selectHyperslab(H5S_SELECT_SET, count, start);
        file.reference(&reg_c, "grp/dset", reg_space);
        file.reference(&reg_s, H5std_string("grp/dset"), reg_space);

        // A second file mounted on the group
        {
            H5File child(FILE_MISC_CHILD, H5F_ACC_TRUNC);
            file.createGroup("mnt");
            file.mount("mnt", child, PropList::DEFAULT);
            file.unmount("mnt");
            file.mount(H5std_string("mnt"), child, PropList::DEFAULT);
            file.unmount(H5std_string("mnt"));
        }

        // File access property list, open object ids and VFD handle
        FileAccPropList fapl = file.getAccessPlist();
        verify_val(fapl.getDriver(), FileAccPropList().getDriver(), "H5File::getAccessPlist", __LINE__,
                   __FILE__);
        ssize_t nobjs = file.getObjCount();
        hid_t  *oids  = new hid_t[static_cast<size_t>(nobjs)];
        file.getObjIDs(H5F_OBJ_ALL, static_cast<size_t>(nobjs), oids);
        delete[] oids;
        void *handle = NULL;
        file.getVFDHandle(&handle);
        CHECK(handle, static_cast<void *>(NULL), "H5File::getVFDHandle", __LINE__, __FILE__);

        // Reopen the file with both names of the function
        attr_id.close();
        deref.close();
        dset.close();
        grp.close();
        grp_copy.close();
        file.reOpen();
        file.reopen();
        verify_val(file.nameExists("hard7"), true, "H5File::reOpen", __LINE__, __FILE__);
        file.close();
        file_copy.close();

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_file_and_location()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/* A conversion function that does nothing, for registerFunc() */
static herr_t
noop_conv(hid_t, hid_t, H5T_cdata_t *cdata, size_t, size_t, size_t, void *, void *, hid_t)
{
    if (cdata->command == H5T_CONV_INIT)
        cdata->need_bkg = H5T_BKG_NO;
    return 0;
}

/*-------------------------------------------------------------------------
 * Function:    test_datatypes
 *
 * Purpose      Test the datatype class functions not covered elsewhere.
 *-------------------------------------------------------------------------
 */
static void
test_datatypes()
{
    SUBTEST("Datatype class functions");

    try {
        H5File file(FILE_MISC, H5F_ACC_TRUNC);

        // Atomic type properties
        IntType      itype(PredType::NATIVE_INT);
        H5std_string order_str;
        itype.getOrder(order_str);
        verify_val(order_str.empty(), false, "AtomType::getOrder", __LINE__, __FILE__);
        itype.setOrder(H5T_ORDER_BE);
        verify_val(static_cast<int>(itype.getOrder()), static_cast<int>(H5T_ORDER_BE), "AtomType::setOrder",
                   __LINE__, __FILE__);
        itype.setPrecision(16);
        verify_val(itype.getPrecision(), static_cast<size_t>(16), "AtomType::getPrecision", __LINE__,
                   __FILE__);
        itype.setOffset(8);
        verify_val(itype.getOffset(), 8, "AtomType::getOffset", __LINE__, __FILE__);
        itype.setPad(H5T_PAD_ONE, H5T_PAD_ZERO);
        H5T_pad_t lsb, msb;
        itype.getPad(lsb, msb);
        verify_val(static_cast<int>(lsb), static_cast<int>(H5T_PAD_ONE), "AtomType::getPad", __LINE__,
                   __FILE__);
        itype.setSign(H5T_SGN_NONE);
        verify_val(static_cast<int>(itype.getSign()), static_cast<int>(H5T_SGN_NONE), "IntType::setSign",
                   __LINE__, __FILE__);

        // Floating-point type properties
        FloatType ftype(PredType::NATIVE_DOUBLE);
        size_t    spos, epos, esize, mpos, msize;
        ftype.getFields(spos, epos, esize, mpos, msize);
        ftype.setFields(spos, epos, esize, mpos, msize);
        size_t ebias = ftype.getEbias();
        ftype.setEbias(ebias);
        verify_val(ftype.getEbias(), ebias, "FloatType::getEbias", __LINE__, __FILE__);
        H5std_string norm_str, pad_str;
        ftype.setNorm(H5T_NORM_IMPLIED);
        verify_val(static_cast<int>(ftype.getNorm(norm_str)), static_cast<int>(H5T_NORM_IMPLIED),
                   "FloatType::getNorm", __LINE__, __FILE__);
        ftype.setInpad(H5T_PAD_ZERO);
        verify_val(static_cast<int>(ftype.getInpad(pad_str)), static_cast<int>(H5T_PAD_ZERO),
                   "FloatType::getInpad", __LINE__, __FILE__);

        // String type
        StrType stype(PredType::C_S1, 8);
        stype.setCset(H5T_CSET_UTF8);
        verify_val(static_cast<int>(stype.getCset()), static_cast<int>(H5T_CSET_UTF8), "StrType::setCset",
                   __LINE__, __FILE__);

        // Enum type: constructors, members and lookups
        EnumType etype(sizeof(int));
        int      val = 1;
        etype.insert(H5std_string("ONE"), &val);
        val = 2;
        etype.insert("TWO", &val);
        verify_val(etype.nameOf(&val, 8), H5std_string("TWO"), "EnumType::nameOf", __LINE__, __FILE__);
        etype.valueOf("ONE", &val);
        verify_val(val, 1, "EnumType::valueOf", __LINE__, __FILE__);
        etype.valueOf(H5std_string("TWO"), &val);
        verify_val(val, 2, "EnumType::valueOf", __LINE__, __FILE__);
        verify_val(etype.getMemberIndex(H5std_string("TWO")), 1, "EnumType::getMemberIndex", __LINE__,
                   __FILE__);
        etype.getMemberValue(0, &val);
        verify_val(val, 1, "EnumType::getMemberValue", __LINE__, __FILE__);
        IntType  short_type(PredType::NATIVE_SHORT);
        EnumType etype_from_int(short_type);
        EnumType etype_from_id(etype.getId());
        verify_val(etype_from_id.getNmembers(), 2, "EnumType(hid_t)", __LINE__, __FILE__);

        // Variable-length types
        VarLenType vtype_default;
        VarLenType vtype(PredType::NATIVE_INT);
        VarLenType vtype_ptr(&PredType::NATIVE_INT);
        hid_t      vlen_tid = H5Tvlen_create(H5T_NATIVE_INT);
        VarLenType vtype_id(vlen_tid); // adds a reference to vlen_tid
        H5Tclose(vlen_tid);
        vtype.encode();
        DataType *vdecoded = vtype.decode();
        verify_val(*vdecoded == vtype, true, "VarLenType::decode", __LINE__, __FILE__);
        delete vdecoded;

        // DataType encode/decode, tags, locking and conversion paths
        DataType otype(H5T_OPAQUE, 4);
        otype.setTag("tag_a");
        otype.setTag(H5std_string("tag_b"));
        verify_val(otype.getTag(), H5std_string("tag_b"), "DataType::getTag", __LINE__, __FILE__);
        otype.encode();
        DataType *odecoded = otype.decode();
        verify_val(odecoded->getTag(), H5std_string("tag_b"), "DataType::decode", __LINE__, __FILE__);
        delete odecoded;
        DataType otype2(H5T_OPAQUE, 4);
        otype2.setTag("tag_c");
        otype.registerFunc(H5T_PERS_HARD, "tmisc_conv1", otype2, noop_conv);
        otype.registerFunc(H5T_PERS_HARD, H5std_string("tmisc_conv2"), otype2, noop_conv);
        H5T_cdata_t *cdata = NULL;
        verify_val(otype.find(otype2, &cdata) == noop_conv, true, "DataType::find", __LINE__, __FILE__);
        otype.unregister(H5T_PERS_HARD, "tmisc_conv1", otype2, noop_conv);
        otype.unregister(H5T_PERS_HARD, H5std_string("tmisc_conv2"), otype2, noop_conv);
        DataType locked(PredType::NATIVE_INT);
        locked.lock();

        // Predefined types cannot be committed
        PredType ptype = PredType::NATIVE_INT;
        ptype          = PredType::NATIVE_LONG;
        try {
            ptype.commit(file, "pred");
        }
        catch (DataTypeIException &) {
            // expected
        }
        try {
            (void)ptype.committed();
        }
        catch (DataTypeIException &) {
            // expected
        }

        // Compound type with enum, compound and VL members
        CompType inner(sizeof(int));
        inner.insertMember("i", 0, PredType::NATIVE_INT);
        size_t   offset = 0;
        CompType ctype(static_cast<size_t>(64));
        ctype.insertMember("e", offset, etype);
        offset += etype.getSize();
        ctype.insertMember("c", offset, inner);
        offset += inner.getSize();
        ctype.insertMember("v", offset, vtype);
        verify_val(ctype.getMemberIndex(H5std_string("v")), 2, "CompType::getMemberIndex", __LINE__,
                   __FILE__);
        verify_val(ctype.getMemberEnumType(0).getNmembers(), 2, "CompType::getMemberEnumType", __LINE__,
                   __FILE__);
        verify_val(ctype.getMemberCompType(1).getNmembers(), 1, "CompType::getMemberCompType", __LINE__,
                   __FILE__);
        VarLenType vmember = ctype.getMemberVarLenType(2);
        ctype.pack();
        verify_val(ctype.getSize() < static_cast<size_t>(64), true, "CompType::pack", __LINE__, __FILE__);

        // Commit types, then open them by name through each interface
        IntType(PredType::NATIVE_INT).commit(file, "int");
        FloatType(PredType::NATIVE_FLOAT).commit(file, "float");
        StrType(PredType::C_S1, 4).commit(file, "str");
        etype.commit(file, "enum");
        vtype.commit(file, "vlen");
        ctype.commit(file, "compound");
        hsize_t arr_dims[1] = {3};
        ArrayType(PredType::NATIVE_INT, 1, arr_dims).commit(file, "array");

        DataType   dt1(file, "int");
        DataType   dt2(file, H5std_string("int"));
        DataType   dt3 = file.openDataType(H5std_string("int"));
        IntType    it1(file, "int");
        IntType    it2(file, H5std_string("int"));
        IntType    it3 = file.openIntType(H5std_string("int"));
        FloatType  ft1(file, "float");
        FloatType  ft2(file, H5std_string("float"));
        FloatType  ft3 = file.openFloatType("float");
        FloatType  ft4 = file.openFloatType(H5std_string("float"));
        StrType    st1(file, "str");
        StrType    st2(file, H5std_string("str"));
        EnumType   et1(file, "enum");
        EnumType   et2(file, H5std_string("enum"));
        VarLenType vt1(file, "vlen");
        VarLenType vt2(file, H5std_string("vlen"));
        VarLenType vt3 = file.openVarLenType("vlen");
        VarLenType vt4 = file.openVarLenType(H5std_string("vlen"));
        CompType   ct1(file, "compound");
        CompType   ct2(file, H5std_string("compound"));
        ArrayType  at1(file, "array");
        ArrayType  at2(file, H5std_string("array"));
        ArrayType  at3 = file.openArrayType("array");
        ArrayType  at4 = file.openArrayType(H5std_string("array"));
        verify_val(at4.getArrayNDims(), 1, "CommonFG::openArrayType", __LINE__, __FILE__);
        verify_val(et2.getNmembers(), 2, "EnumType(H5Location, name)", __LINE__, __FILE__);

        // Datatypes of datasets
        DataSpace scalar(H5S_SCALAR);
        DataSet   fds = file.createDataSet("fds", PredType::NATIVE_DOUBLE, scalar);
        DataSet   sds = file.createDataSet("sds", st1, scalar);
        DataSet   eds = file.createDataSet("eds", etype, scalar);
        DataSet   vds = file.createDataSet("vds", vtype, scalar);
        FloatType fds_type(fds);
        StrType   sds_type(sds);
        EnumType  eds_type(eds);
        verify_val(fds_type.getSize(), sizeof(double), "FloatType(DataSet)", __LINE__, __FILE__);
        verify_val(sds.getStrType().getSize(), sds_type.getSize(), "AbstractDs::getStrType", __LINE__,
                   __FILE__);
        verify_val(eds.getEnumType().getNmembers(), eds_type.getNmembers(), "AbstractDs::getEnumType",
                   __LINE__, __FILE__);
        verify_val(vds.getVarLenType().getSuper() == PredType::NATIVE_INT, true, "AbstractDs::getVarLenType",
                   __LINE__, __FILE__);

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_datatypes()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_dataset_and_dataspace
 *
 * Purpose      Test the DataSet and DataSpace functions not covered
 *              elsewhere.
 *-------------------------------------------------------------------------
 */
static herr_t
sum_elems_cb(void *elem, hid_t, unsigned, const hsize_t *, void *operator_data)
{
    *static_cast<int *>(operator_data) += *static_cast<int *>(elem);
    return 0;
}

static void
test_dataset_and_dataspace()
{
    SUBTEST("DataSet and DataSpace functions");

    try {
        H5File file(FILE_MISC, H5F_ACC_TRUNC);

        // A contiguous integer dataset
        hsize_t            dims[1] = {6};
        DataSpace          space(1, dims);
        DataSet            dset = file.createDataSet("ints", PredType::NATIVE_INT, space);
        H5D_space_status_t status;
        dset.getSpaceStatus(status);
        verify_val(static_cast<int>(status), static_cast<int>(H5D_SPACE_STATUS_NOT_ALLOCATED),
                   "DataSet::getSpaceStatus", __LINE__, __FILE__);
        int data[6] = {1, 2, 3, 4, 5, 6};
        dset.write(data, PredType::NATIVE_INT);
        verify_val(dset.getStorageSize(), static_cast<hsize_t>(sizeof(data)), "DataSet::getStorageSize",
                   __LINE__, __FILE__);
        verify_val(dset.getOffset() != HADDR_UNDEF, true, "DataSet::getOffset", __LINE__, __FILE__);
        hid_t   did = H5Dopen2(file.getId(), "ints", H5P_DEFAULT);
        DataSet dset_id(did); // adds a reference to did
        H5Dclose(did);
        verify_val(dset_id.getStorageSize(), static_cast<hsize_t>(sizeof(data)), "DataSet(hid_t)", __LINE__,
                   __FILE__);

        // Iterate over the elements of a memory buffer
        int sum = 0;
        dset.iterateElems(data, PredType::NATIVE_INT, space, sum_elems_cb, &sum);
        verify_val(sum, 21, "DataSet::iterateElems", __LINE__, __FILE__);

        // Fill memory buffers
        int fill = 7;
        dset.fillMemBuf(&fill, PredType::NATIVE_INT, data, PredType::NATIVE_INT, space);
        verify_val(data[5], 7, "DataSet::fillMemBuf", __LINE__, __FILE__);
        dset.fillMemBuf(data, PredType::NATIVE_INT, space);
        verify_val(data[5], 0, "DataSet::fillMemBuf", __LINE__, __FILE__);

        // Variable-length data: buffer size and reclaiming read data
        VarLenType vtype(PredType::NATIVE_INT);
        hsize_t    vdims[1] = {2};
        DataSpace  vspace(1, vdims);
        DataSet    vdset = file.createDataSet("vlen", vtype, vspace);
        int        v0[1] = {1}, v1[2] = {2, 3};
        hvl_t      wvl[2], rvl[2];
        wvl[0].len = 1;
        wvl[0].p   = v0;
        wvl[1].len = 2;
        wvl[1].p   = v1;
        vdset.write(wvl, vtype);
        verify_val(vdset.getVlenBufSize(vtype, vspace), static_cast<hsize_t>(3 * sizeof(int)),
                   "DataSet::getVlenBufSize", __LINE__, __FILE__);
        vdset.read(rvl, vtype);
        DataSet::vlenReclaim(rvl, vtype, vspace);
        vdset.read(rvl, vtype);
        DataSet::vlenReclaim(vtype, vspace, DSetMemXferPropList::DEFAULT, rvl);

        // Dataspace extents and selections
        hsize_t   cur[2] = {4, 5};
        DataSpace s2(H5S_SIMPLE);
        s2.setExtentSimple(2, cur);
        verify_val(s2.getSimpleExtentNpoints(), static_cast<hssize_t>(20), "DataSpace::setExtentSimple",
                   __LINE__, __FILE__);
        DataSpace s3;
        s2.extentCopy(s3);
        verify_val(s3.getSimpleExtentNpoints(), static_cast<hssize_t>(20), "DataSpace::extentCopy", __LINE__,
                   __FILE__);
        s3.selectNone();
        verify_val(s3.getSelectNpoints(), static_cast<hssize_t>(0), "DataSpace::selectNone", __LINE__,
                   __FILE__);
        s3.selectAll();
        verify_val(s3.getSelectNpoints(), static_cast<hssize_t>(20), "DataSpace::selectAll", __LINE__,
                   __FILE__);
        hsize_t start[2] = {2, 3}, count[2] = {2, 2};
        s3.selectHyperslab(H5S_SELECT_SET, count, start);
        verify_val(s3.selectValid(), true, "DataSpace::selectValid", __LINE__, __FILE__);
        hssize_t off[2] = {1, 1};
        s3.offsetSimple(off);
        verify_val(s3.selectValid(), false, "DataSpace::offsetSimple", __LINE__, __FILE__);
        s3.setExtentNone();
        verify_val(static_cast<int>(s3.getSimpleExtentType()), static_cast<int>(H5S_NULL),
                   "DataSpace::setExtentNone", __LINE__, __FILE__);

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_dataset_and_dataspace()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_class_names_and_copies
 *
 * Purpose      Test the class names returned by fromClass(), the deleting
 *              destructors, and constructors and overloads not used by the
 *              other tests.
 *-------------------------------------------------------------------------
 */
/* Verifies the class name of an object through its base class */
static void
verify_class(const IdComponent &obj, const char *name)
{
    verify_val(obj.fromClass(), H5std_string(name), "fromClass", __LINE__, __FILE__);
}

static void
test_class_names_and_copies()
{
    SUBTEST("Class names, copies and deleting destructors");

    try {
        // Class names, called through the base class so that the class's
        // own fromClass() runs rather than an inlined copy
        hsize_t   dims[1] = {2};
        IntType   itype(PredType::NATIVE_INT);
        DataSpace space(1, dims);
        verify_class(ArrayType(PredType::NATIVE_INT, 1, dims), "ArrayType");
        verify_val(itype.AtomType::fromClass(), H5std_string("AtomType"), "AtomType::fromClass", __LINE__,
                   __FILE__);
        verify_class(Attribute(), "Attribute");
        verify_class(CompType(sizeof(int)), "CompType");
        verify_class(space, "DataSpace");
        verify_class(EnumType(sizeof(int)), "EnumType");
        verify_class(FloatType(PredType::NATIVE_FLOAT), "FloatType");
        verify_val(space.IdComponent::fromClass(), H5std_string("IdComponent"), "IdComponent::fromClass",
                   __LINE__, __FILE__);
        verify_class(PredType::NATIVE_INT, "PredType");
        verify_class(StrType(PredType::C_S1), "StrType");
        verify_class(VarLenType(PredType::NATIVE_INT), "VarLenType");
        verify_class(PropList(), "PropList");
        verify_class(FileAccPropList(), "FileAccPropList");
        verify_class(FileCreatPropList(), "FileCreatPropList");
        verify_class(DSetAccPropList(), "DSetAccPropList");
        verify_class(DSetCreatPropList(), "DSetCreatPropList");
        verify_class(DSetMemXferPropList(), "DSetMemXferPropList");
        verify_class(LinkAccPropList(), "LinkAccPropList");
        verify_class(LinkCreatPropList(), "LinkCreatPropList");
        verify_class(ObjCreatPropList(), "ObjCreatPropList");

        // Copy constructors of property lists
        DSetAccPropList   dapl;
        DSetAccPropList   dapl_copy(dapl);
        LinkAccPropList   lapl;
        LinkAccPropList   lapl_copy(lapl);
        LinkCreatPropList lcpl;
        LinkCreatPropList lcpl_copy(lcpl);
        verify_val(dapl_copy.getId(), dapl.getId(), "DSetAccPropList copy constructor", __LINE__, __FILE__);

        // Datatype from an existing id; it adds a reference to the id
        hid_t   tid = H5Tcopy(H5T_NATIVE_INT);
        IntType itype_id(tid);
        H5Tclose(tid);
        verify_val(itype_id.getSize(), sizeof(int), "IntType(hid_t)", __LINE__, __FILE__);

        // Deleting destructors, through a base class pointer where possible
        Exception *exceptions[] = {
            new Exception(),           new FileIException(),     new GroupIException(),
            new DataSpaceIException(), new DataTypeIException(), new ObjHeaderIException(),
            new PropListIException(),  new DataSetIException(),  new AttributeIException(),
            new ReferenceException(),  new LibraryIException(),  new LocationException(),
            new IdComponentException()};
        for (size_t i = 0; i < sizeof(exceptions) / sizeof(exceptions[0]); i++)
            delete exceptions[i];
        PropList *plists[] = {new FileAccPropList(),   new FileCreatPropList(),   new DSetAccPropList(),
                              new DSetCreatPropList(), new DSetMemXferPropList(), new LinkAccPropList(),
                              new LinkCreatPropList(), new ObjCreatPropList()};
        for (size_t i = 0; i < sizeof(plists) / sizeof(plists[0]); i++)
            delete plists[i];

        // File-level functions: object count of the root group, a datatype
        // dereferenced from a location, committing a predefined type by
        // string name and replacing a file's id
        H5File file(FILE_MISC, H5F_ACC_TRUNC);
        IntType(PredType::NATIVE_INT).commit(file, "int");
        verify_val(file.H5Location::getNumObjs(), static_cast<hsize_t>(1), "H5Location::getNumObjs", __LINE__,
                   __FILE__);
        hobj_ref_t ref;
        file.reference(&ref, "int");
        DataType deref_type(file, &ref);
        verify_val(deref_type.getSize(), sizeof(int), "DataType(H5Location, ref)", __LINE__, __FILE__);
        deref_type.close();
        try {
            PredType ptype = PredType::NATIVE_INT;
            ptype.commit(file, H5std_string("pred"));
        }
        catch (DataTypeIException &) {
            // expected
        }
        hid_t  fid = H5Fopen(FILE_MISC.c_str(), H5F_ACC_RDONLY, H5P_DEFAULT);
        H5File other;
        other.setId(fid);
        verify_val(other.getId(), fid, "IdComponent::setId", __LINE__, __FILE__);
        other.close();
        file.close();

        PASSED();
    }
    catch (Exception &E) {
        issue_fail_msg("test_class_names_and_copies()", __LINE__, __FILE__, E.getCDetailMsg());
    }
}

/*-------------------------------------------------------------------------
 * Function:    test_misc
 *
 * Purpose      Main miscellaneous API testing routine
 *-------------------------------------------------------------------------
 */
extern "C" void
test_misc(void H5_ATTR_UNUSED *params)
{
    // Output message about test being performed
    MESSAGE(5, ("Testing Miscellaneous API Functions\n"));

    test_exceptions();
    test_library_and_ids();
    test_file_and_location();
    test_datatypes();
    test_dataset_and_dataspace();
    test_class_names_and_copies();
}

/*-------------------------------------------------------------------------
 * Function:    cleanup_misc
 *
 * Purpose      Cleanup temporary test files
 *-------------------------------------------------------------------------
 */
extern "C" void
cleanup_misc(void H5_ATTR_UNUSED *params)
{
    if (GetTestCleanup()) {
        HDremove(FILE_MISC.c_str());
        HDremove(FILE_MISC_CHILD.c_str());
    }
}

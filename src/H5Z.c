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

#include "H5Zmodule.h" /* This source code file is part of the H5Z module */

#include "H5private.h"   /* Generic Functions   */
#include "H5Dprivate.h"  /* Dataset functions   */
#include "H5Eprivate.h"  /* Error handling      */
#include "H5Fprivate.h"  /* File                */
#include "H5Iprivate.h"  /* IDs                 */
#include "H5MMprivate.h" /* Memory management   */
#include "H5Oprivate.h"  /* Object headers      */
#include "H5Pprivate.h"  /* Property lists      */
#include "H5PLprivate.h" /* Plugins             */
#include "H5Sprivate.h"  /* Dataspace functions */
#include "H5Zpkg.h"      /* Data filters        */

/* This module can collect and optionally dump some simple filter statistics
 * to stdout. If you want to do this, you need to define H5Z_DEBUG and set
 * the DUMP_DEBUG_STATS_g flag to true.
 */

/* Local Macros */

#define H5Z_FIND_NOT_FOUND                                                                                   \
    -2 /* Indicates that H5Z_find*() did not find the filter but otherwise did not                           \
          encounter an error */

/* Local typedefs */
#ifdef H5Z_DEBUG
typedef struct H5Z_stats_t {
    struct {
        hsize_t       total;  /* total number of bytes processed */
        hsize_t       errors; /* bytes of total attributable to errors */
        H5_timevals_t times;  /* execution time including errors */
    } stats[2];               /* 0 = output, 1 = input */
} H5Z_stats_t;
#endif /* H5Z_DEBUG */

typedef struct H5Z_object_t {
    H5Z_filter_t filter_id; /* ID of the filter we're looking for */
    htri_t       found;     /* Whether we find an object using the filter */
#ifdef H5_HAVE_PARALLEL
    bool sanity_checked; /* Whether the sanity check for collectively calling H5Zunregister has been done */
#endif                   /* H5_HAVE_PARALLEL */
} H5Z_object_t;

/* Enumerated type for dataset creation prelude callbacks */
typedef enum {
    H5Z_PRELUDE_CAN_APPLY, /* Call "can apply" callback */
    H5Z_PRELUDE_SET_LOCAL  /* Call "set local" callback */
} H5Z_prelude_type_t;

/* Package initialization variable */
bool H5_PKG_INIT_VAR = false;

/* Local variables */
static size_t       H5Z_table_alloc_g = 0;
static size_t       H5Z_table_used_g  = 0;
static H5Z_entry_t *H5Z_table_g       = NULL;

/* Names of the library filters, reserved even in builds that omit them */
static const char *const H5Z_reserved_names_g[] = {"deflate", "shuffle", "fletcher32",
                                                   "szip",    "nbit",    "scaleoffset"};
#ifdef H5Z_DEBUG
static H5Z_stats_t *H5Z_stat_table_g = NULL;
/* Set to true if you want to dump compression statistics to stdout */
static const bool DUMP_DEBUG_STATS_g = false;
#endif /* H5Z_DEBUG */

/* Local functions */
static herr_t              H5Z__validate_class4_name(const char *name);
static const H5Z_class3_t *H5Z__upgrade_class_vers(const void *cls, H5Z_class3_t *cls3_buf);
static herr_t              H5Z__register_plugin(const void *cls, H5Z_filter_t id);
static void                H5Z__entry_release(H5Z_entry_t *entry);
static herr_t              H5Z__insert_entry(const H5Z_entry_t *entry);
static size_t H5Z__call_filter(const H5Z_entry_t *entry, unsigned flags, const H5Z_filter_info_t *filter,
                               hid_t dxpl_id, size_t ndims, const hsize_t *scaled, size_t nbytes,
                               size_t *buf_size, void **buf);
static int    H5Z__find_idx(H5Z_filter_t id);
static int    H5Z__find_idx_load(const H5Z_filter_info_t *filter, bool required);
static herr_t H5Z__prepare_config(const H5Z_entry_t *entry, const H5Z_filter_info_t *filter);
static int    H5Z__check_unregister_dset_cb(void *obj_ptr, hid_t obj_id, void *key);
static int    H5Z__check_unregister_group_cb(void *obj_ptr, hid_t obj_id, void *key);
static int    H5Z__flush_file_cb(void *obj_ptr, hid_t obj_id, void *key);

/*-------------------------------------------------------------------------
 * Function: H5Z__init_package
 *
 * Purpose:  Initializes the data filter layer.
 *
 * Return:      Success:        non-negative
 *              Failure:        negative
 *-------------------------------------------------------------------------
 */
herr_t
H5Z__init_package(void)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Filter parameter string parser */
    if (H5Z__config_init() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to initialize filter parameter parser");

    /* Internal filters */
    if (H5Z__shuffle_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register shuffle filter");
    if (H5Z__fletcher32_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register fletcher32 filter");
    if (H5Z__nbit_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register nbit filter");
    if (H5Z__scaleoffset_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register scaleoffset filter");

        /* External filters */
#ifdef H5_HAVE_FILTER_DEFLATE
    if (H5Z__deflate_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register deflate filter");
#endif /* H5_HAVE_FILTER_DEFLATE */
#ifdef H5_HAVE_FILTER_SZIP
    if (H5Z__szip_register() < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register szip filter");
#endif /* H5_HAVE_FILTER_SZIP */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__init_package() */

/*-------------------------------------------------------------------------
 * Function: H5Z_term_package
 *
 * Purpose:  Terminate the H5Z layer.
 *
 * Return:   void
 *-------------------------------------------------------------------------
 */
int
H5Z_term_package(void)
{
    int n = 0;

    FUNC_ENTER_NOAPI_NOINIT_NOERR

    if (H5_PKG_INIT_VAR) {
#ifdef H5Z_DEBUG
        char   comment[16], bandwidth[32];
        int    dir, nprint = 0;
        size_t i;

        if (DUMP_DEBUG_STATS_g) {
            for (i = 0; i < H5Z_table_used_g; i++) {
                for (dir = 0; dir < 2; dir++) {
                    struct {
                        char *user;
                        char *system;
                        char *elapsed;
                    } timestrs = {H5_timer_get_time_string(H5Z_stat_table_g[i].stats[dir].times.user),
                                  H5_timer_get_time_string(H5Z_stat_table_g[i].stats[dir].times.system),
                                  H5_timer_get_time_string(H5Z_stat_table_g[i].stats[dir].times.elapsed)};
                    if (0 == H5Z_stat_table_g[i].stats[dir].total)
                        goto next;

                    if (0 == nprint++) {
                        /* Print column headers */
                        fprintf(stdout, "H5Z: filter statistics "
                                        "accumulated over life of library:\n");
                        fprintf(stdout, "   %-16s %10s %10s %8s %8s %8s %10s\n", "Filter", "Total", "Errors",
                                "User", "System", "Elapsed", "Bandwidth");
                        fprintf(stdout, "   %-16s %10s %10s %8s %8s %8s %10s\n", "------", "-----", "------",
                                "----", "------", "-------", "---------");
                    } /* end if */

                    {
                        const char *label = H5Z_table_g[i].base.name;
                        strncpy(comment, label ? label : "", sizeof comment);
                        comment[sizeof(comment) - 1] = '\0';
                    }

                    /*
                     * Format bandwidth to have four significant digits and
                     * units of `B/s', `kB/s', `MB/s', `GB/s', or `TB/s' or
                     * the word `Inf' if the elapsed time is zero.
                     */
                    H5_bandwidth(bandwidth, sizeof(bandwidth), (double)(H5Z_stat_table_g[i].stats[dir].total),
                                 H5Z_stat_table_g[i].stats[dir].times.elapsed);

                    /* Print the statistics */
                    fprintf(stdout, "   %s%-15s %10" PRIdHSIZE " %10" PRIdHSIZE " %8s %8s %8s %10s\n",
                            (dir ? "<" : ">"), comment, H5Z_stat_table_g[i].stats[dir].total,
                            H5Z_stat_table_g[i].stats[dir].errors, timestrs.user, timestrs.system,
                            timestrs.elapsed, bandwidth);
next:
                    free(timestrs.user);
                    free(timestrs.system);
                    free(timestrs.elapsed);
                } /* end for */
            }     /* end for */
        }         /* end if */
#endif            /* H5Z_DEBUG */

        /* Free the table of filters */
        if (H5Z_table_g) {
            size_t u;

            for (u = 0; u < H5Z_table_used_g; u++)
                H5Z__entry_release(&H5Z_table_g[u]);
            H5Z_table_g = (H5Z_entry_t *)H5MM_xfree(H5Z_table_g);

#ifdef H5Z_DEBUG
            H5Z_stat_table_g = (H5Z_stats_t *)H5MM_xfree(H5Z_stat_table_g);
#endif /* H5Z_DEBUG */
            H5Z_table_used_g = H5Z_table_alloc_g = 0;

            n++;
        } /* end if */

        /* Mark interface as closed */
        if (0 == n)
            H5_PKG_INIT_VAR = false;
    } /* end if */

    FUNC_LEAVE_NOAPI(n)
} /* end H5Z_term_package() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__validate_class4_name
 *
 * Purpose:     Check that a class4 filter name is at most
 *              H5Z_FILTER_NAME_MAX_LEN bytes of [A-Za-z0-9_.-] starting with
 *              a letter, so it is safe to store in the file, use on a command
 *              line, and print in tool output, and cannot be mistaken for a
 *              decimal filter ID.  (isalnum() is avoided because it is
 *              locale-dependent.)
 *
 * Return:      SUCCEED/FAIL
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__validate_class4_name(const char *name)
{
    size_t len;
    size_t i;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    if (name == NULL)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "name must not be NULL for H5Z_class4_t");
    if ((len = strlen(name)) == 0)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "name must not be empty for H5Z_class4_t");
    if (len > H5Z_FILTER_NAME_MAX_LEN)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "name exceeds H5Z_FILTER_NAME_MAX_LEN (%u) bytes",
                    H5Z_FILTER_NAME_MAX_LEN);

    if (!((name[0] >= 'A' && name[0] <= 'Z') || (name[0] >= 'a' && name[0] <= 'z')))
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "H5Z_class4_t name must start with a letter");

    for (i = 0; i < len; i++) {
        unsigned char c = (unsigned char)name[i];

        if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' ||
              c == '.' || c == '-'))
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL,
                        "H5Z_class4_t name contains a byte outside [A-Za-z0-9_.-] at offset %zu", i);
    }

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__validate_class4_name() */

/*-------------------------------------------------------------------------
 * Function: H5Zregister
 *
 * Purpose:  This function registers a new filter
 *
 * Return:   Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Zregister(const void *cls)
{
    const H5Z_class3_t *cls_real;            /* "Real" class pointer */
    herr_t              ret_value = SUCCEED; /* Return value */
    H5Z_class3_t        cls_new;             /* Translated class struct */

    FUNC_ENTER_API(FAIL)

    /* Check args */
    if (cls == NULL)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter class");

    /* A class4 filter is registered as is, not translated to H5Z_class3_t as
     * the older classes are below: its filter callback has a different
     * signature.  H5Z_entry_t, the table's own type, holds either kind. */
    if (((const H5Z_class3_t *)cls)->version == H5Z_CLASS_T_VERS_4) {
        const H5Z_class4_t *cls4 = (const H5Z_class4_t *)cls;

        if (cls4->id < 0 || cls4->id > H5Z_FILTER_MAX)
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");
        if (cls4->id < H5Z_FILTER_RESERVED)
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "unable to modify predefined filters");
        if (cls4->filter == NULL)
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "no filter function specified");
        if (H5Z__validate_class4_name(cls4->name) < 0)
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid H5Z_class4_t name");

        if (H5Z_register4(cls4) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register filter");

        HGOTO_DONE(SUCCEED);
    }

    /* Upgrade class version if necessary */
    if (NULL == (cls_real = H5Z__upgrade_class_vers(cls, &cls_new)))
        HGOTO_ERROR(H5E_PLINE, H5E_CANTUPDATE, FAIL, "can't upgrade filter class version");

    assert(cls_real->version == H5Z_CLASS_T_VERS_3);

    if (cls_real->id < 0 || cls_real->id > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");
    if (cls_real->id < H5Z_FILTER_RESERVED)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "unable to modify predefined filters");
    if (cls_real->filter == NULL)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "no filter function specified");

    /* Do it */
    if (H5Z_register(cls_real) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register filter");

done:
    FUNC_LEAVE_API(ret_value)
}

/*-------------------------------------------------------------------------
 * Function: H5Z__insert_entry
 *
 * Purpose:  Add ENTRY to the filter table, replacing any entry with the
 *           same ID.
 *
 * Return:   Non-negative on success / Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__insert_entry(const H5Z_entry_t *entry)
{
    H5Z_entry_t copy = *entry;
    size_t      i;
    herr_t      ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    /* The table keeps its own copies of the strings, so a registrant may free
     * its name and description after registering */
    copy.base.name   = NULL;
    copy.description = NULL;
    if (entry->base.name && NULL == (copy.base.name = H5MM_xstrdup(entry->base.name)))
        HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "can't copy filter name");
    if (entry->description && NULL == (copy.description = H5MM_xstrdup(entry->description)))
        HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "can't copy filter description");

    /* Is the filter already registered? */
    for (i = 0; i < H5Z_table_used_g; i++)
        if (H5Z_table_g[i].base.id == entry->base.id)
            break;

    if (i >= H5Z_table_used_g) {
        /* Filter not already registered - grow table if needed */
        if (H5Z_table_used_g >= H5Z_table_alloc_g) {
            size_t       n         = MAX(H5Z_MAX_NFILTERS, 2 * H5Z_table_alloc_g);
            H5Z_entry_t *new_table = NULL;
#ifdef H5Z_DEBUG
            H5Z_stats_t *new_stat = (H5Z_stats_t *)H5MM_realloc(H5Z_stat_table_g, n * sizeof(H5Z_stats_t));
            if (!new_stat)
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "unable to extend filter statistics table");
            H5Z_stat_table_g = new_stat;
#endif /* H5Z_DEBUG */
            new_table = (H5Z_entry_t *)H5MM_realloc(H5Z_table_g, n * sizeof(H5Z_entry_t));
            if (!new_table)
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "unable to extend filter table");
            H5Z_table_g       = new_table;
            H5Z_table_alloc_g = n;
        }

        i              = H5Z_table_used_g++;
        H5Z_table_g[i] = copy;
#ifdef H5Z_DEBUG
        memset(H5Z_stat_table_g + i, 0, sizeof(H5Z_stats_t));
#endif /* H5Z_DEBUG */
    }
    else {
        H5Z__entry_release(&H5Z_table_g[i]);
        H5Z_table_g[i] = copy;
    }

done:
    if (ret_value < 0)
        H5Z__entry_release(&copy);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__insert_entry() */

/*-------------------------------------------------------------------------
 * Function: H5Z__entry_release
 *
 * Purpose:  Free the strings a filter table entry owns.
 *
 * Return:   void
 *-------------------------------------------------------------------------
 */
static void
H5Z__entry_release(H5Z_entry_t *entry)
{
    FUNC_ENTER_PACKAGE_NOERR

    entry->base.name   = (const char *)H5MM_xfree_const(entry->base.name);
    entry->description = (const char *)H5MM_xfree_const(entry->description);

    FUNC_LEAVE_NOAPI_VOID
} /* end H5Z__entry_release() */

/*-------------------------------------------------------------------------
 * Function: H5Z__upgrade_class_vers
 *
 * Purpose:  Upgrade the version of the H5Z_class_t struct provided in cls
 *           to H5Z_class3_t, if necessary (H5Z_class4_t is never converted). cls3_buf must point to
 *           a buffer with enough space for a H5Z_class3_t, and must be in
 *           scope any time the return value of this function is
 *           dereferenced. If successful, the return value is always
 *           equal to either (H5Z_class3_t *)_cls or cls3_buf.
 *
 * Return:   Pointer to class struct on success
 *           NULL on failure
 *-------------------------------------------------------------------------
 */
static const H5Z_class3_t *
H5Z__upgrade_class_vers(const void *_cls, H5Z_class3_t *cls3_buf)
{
    const H5Z_class3_t *cls       = (const H5Z_class3_t *)_cls;
    const H5Z_class3_t *ret_value = NULL;

#ifdef H5_NO_DEPRECATED_SYMBOLS
    FUNC_ENTER_PACKAGE
#else  /* H5_NO_DEPRECATED_SYMBOLS */
    FUNC_ENTER_PACKAGE_NOERR
#endif /* H5_NO_DEPRECATED_SYMBOLS */

    assert(cls);
    assert(cls3_buf);
    /* An H5Z_class4_t cannot be converted; callers register it directly */
    assert(cls->version != H5Z_CLASS_T_VERS_4);

    /* A library that doesn't know class4 takes its version for a filter ID */
    HDcompile_assert(H5Z_CLASS_T_VERS_4 > H5Z_FILTER_SCALEOFFSET && H5Z_CLASS_T_VERS_4 < H5Z_FILTER_RESERVED);

    HDcompile_assert(offsetof(H5Z_class2_t, version) == offsetof(H5Z_class3_t, version));
#ifndef H5_NO_DEPRECATED_SYMBOLS
    HDcompile_assert(offsetof(H5Z_class1_t, id) == offsetof(H5Z_class3_t, version));
#endif /* H5_NO_DEPRECATED_SYMBOLS */

    /* Check H5Z_class_t version number; this is where a function to convert
     * from an outdated version should be called.
     *
     * If the version number is invalid, we assume that the target of cls is the
     * old style "H5Z_class1_t" structure, which did not contain a version
     * field.  In this structure, the first field is the id.  Since both version
     * and id are integers they will have the same value, and since id must be
     * at least 256, there should be no overlap and the version of the struct
     * can be determined by the value of the first field.
     */
    if ((cls->version == H5Z_CLASS_T_VERS_2) || (cls->version == H5Z_CLASS_T_VERS)) {
        /* This is an old "H5Z_class2_t" */
        const H5Z_class2_t *cls_old = (const H5Z_class2_t *)cls;

        /* Translate to new H5Z_class3_t */
        cls3_buf->version         = H5Z_CLASS_T_VERS_3;
        cls3_buf->id              = cls_old->id;
        cls3_buf->encoder_present = cls_old->encoder_present;
        cls3_buf->decoder_present = cls_old->decoder_present;
        cls3_buf->name            = cls_old->name;
        cls3_buf->can_apply       = cls_old->can_apply;
        cls3_buf->set_local       = cls_old->set_local;
        cls3_buf->filter          = cls_old->filter;
        cls3_buf->feature_flags   = 0;

        /* Set cls_real to point to the translated structure */
        ret_value = cls3_buf;
    } /* end if */
    else if (cls->version != H5Z_CLASS_T_VERS_3) {
#ifndef H5_NO_DEPRECATED_SYMBOLS
        /* Assume it is an old "H5Z_class1_t" instead */
        const H5Z_class1_t *cls_old = (const H5Z_class1_t *)cls;

        /* Translate to new H5Z_class3_t */
        cls3_buf->version         = H5Z_CLASS_T_VERS_3;
        cls3_buf->id              = cls_old->id;
        cls3_buf->encoder_present = 1;
        cls3_buf->decoder_present = 1;
        cls3_buf->name            = cls_old->name;
        cls3_buf->can_apply       = cls_old->can_apply;
        cls3_buf->set_local       = cls_old->set_local;
        cls3_buf->filter          = cls_old->filter;
        cls3_buf->feature_flags   = 0;

        /* Set cls_real to point to the translated structure */
        ret_value = cls3_buf;

#else  /* H5_NO_DEPRECATED_SYMBOLS */
        /* Deprecated symbols not allowed, throw an error */
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, NULL, "invalid H5Z_class_t version number");
#endif /* H5_NO_DEPRECATED_SYMBOLS */
    }  /* end if */
    else
        ret_value = cls;

    assert(ret_value->version == H5Z_CLASS_T_VERS_3);

#ifdef H5_NO_DEPRECATED_SYMBOLS
done:
#endif /* H5_NO_DEPRECATED_SYMBOLS */
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__upgrade_class_vers() */

/*-------------------------------------------------------------------------
 * Function: H5Z_register
 *
 * Purpose:  Same as the public version except this one allows filters
 *           to be set for predefined method numbers < H5Z_FILTER_RESERVED
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_register(const H5Z_class3_t *cls)
{
    H5Z_entry_t entry;
    herr_t      ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(cls);
    assert(cls->version == H5Z_CLASS_T_VERS_3);

    /* Plugins reach here without going through H5Zregister() */
    if (cls->id < 0 || cls->id > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");

    memset(&entry, 0, sizeof(entry));
    H5MM_memcpy(&entry.base, cls, sizeof(H5Z_class3_t));

    if (H5Z__insert_entry(&entry) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to insert filter into table");

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/*-------------------------------------------------------------------------
 * Function: H5Z_register4
 *
 * Purpose:  Register an H5Z_class4_t filter.
 *
 * Return:   Non-negative on success / Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_register4(const H5Z_class4_t *cls)
{
    H5Z_entry_t entry;
    herr_t      ret_value = SUCCEED;

    FUNC_ENTER_NOAPI(FAIL)

    assert(cls);
    assert(cls->version == H5Z_CLASS_T_VERS_4);

    /* A filter that reads its configuration at execution time calls the
     * H5Zconfig_*() accessors, which are HDF5 API calls */
    if ((cls->feature_flags & H5Z_FEAT_FILTER_CONFIG) && (cls->feature_flags & H5Z_FEAT_FILTER_NO_H5_CALLS))
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL,
                    "H5Z_FEAT_FILTER_CONFIG cannot be combined with H5Z_FEAT_FILTER_NO_H5_CALLS "
                    "(lock-free configuration accessors are future work)");

    /* Plugins reach here without going through H5Zregister() */
    if (cls->id < 0 || cls->id > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");
    if (cls->filter == NULL)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "no filter function specified");
    if (H5Z__validate_class4_name(cls->name) < 0)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid H5Z_class4_t filter name");

    /* The library filters' names stay reserved for their IDs even in builds
     * that omit those filters */
    if (cls->id >= H5Z_FILTER_RESERVED) {
        size_t u;

        for (u = 0; u < NELMTS(H5Z_reserved_names_g); u++)
            if (strcmp(cls->name, H5Z_reserved_names_g[u]) == 0)
                HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "filter name '%s' is reserved for a library filter",
                            cls->name);
    }

    /* Names identify class4 filters, so they must be unique among them.
     * Names of older filter classes are free-form and not compared. */
    {
        size_t i;

        for (i = 0; i < H5Z_table_used_g; i++) {
            if (H5Z_table_g[i].base.version < H5Z_CLASS_T_VERS_4)
                continue;
            if (H5Z_table_g[i].base.id == cls->id)
                continue;
            if (H5Z_table_g[i].base.name && strcmp(H5Z_table_g[i].base.name, cls->name) == 0)
                HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL,
                            "filter name '%s' is already registered to filter id %d", cls->name,
                            (int)H5Z_table_g[i].base.id);
        }
    }

    memset(&entry, 0, sizeof(entry));
    entry.base.version         = cls->version;
    entry.base.id              = cls->id;
    entry.base.encoder_present = cls->encoder_present;
    entry.base.decoder_present = cls->decoder_present;
    entry.base.name            = cls->name;
    entry.description          = cls->description;
    entry.base.can_apply       = cls->can_apply;
    entry.base.set_local       = cls->set_local;
    entry.base.feature_flags   = cls->feature_flags;
    entry.filter2              = cls->filter;
    entry.set_config           = cls->set_config;
    entry.get_config           = cls->get_config;

    if (H5Z__insert_entry(&entry) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to insert filter into table");

done:
    FUNC_LEAVE_NOAPI(ret_value)
}

/*-------------------------------------------------------------------------
 * Function:    H5Z__register_plugin
 *
 * Purpose:     Register a filter class struct of any version loaded from a
 *              plugin that was found by filter ID.  An H5Z_class4_t is
 *              registered as is; older versions are upgraded to H5Z_class3_t
 *              first.
 *
 * Return:      Non-negative on success / Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__register_plugin(const void *cls, H5Z_filter_t id)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    assert(cls);

    if (((const H5Z_class3_t *)cls)->version == H5Z_CLASS_T_VERS_4) {
        /* Same rule as H5Zregister(); only the library registers these IDs */
        if (((const H5Z_class4_t *)cls)->id < H5Z_FILTER_RESERVED)
            HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "filter plugin uses a reserved library filter ID");
        if (H5Z_register4((const H5Z_class4_t *)cls) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register filter");
    }
    else {
        const H5Z_class3_t *cls_real;
        H5Z_class3_t        cls_new; /* Translated class struct */

        if (NULL == (cls_real = H5Z__upgrade_class_vers(cls, &cls_new)))
            HGOTO_ERROR(H5E_PLINE, H5E_CANTUPDATE, FAIL, "can't upgrade filter class version");

        /* An unknown version is taken for the ID of an H5Z_class1_t.  Don't
         * let it replace the filter that has that ID. */
        if (cls_real->id != id)
            HGOTO_ERROR(H5E_PLINE, H5E_VERSION, FAIL,
                        "plugin for filter %d has an unsupported filter class version (%d)", (int)id,
                        (int)cls_real->id);
        if (H5Z_register(cls_real) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register filter");
    }

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__register_plugin() */

/*-------------------------------------------------------------------------
 * Function:    H5Zunregister
 *
 * Purpose:     This function unregisters a filter.
 *
 * Return:      Non-negative on success
 *              Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Zunregister(H5Z_filter_t id)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_API(FAIL)

    /* Check args */
    if (id < 0 || id > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");
    if (id < H5Z_FILTER_RESERVED)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "unable to modify predefined filters");

    /* Do it */
    if (H5Z__unregister(id) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to unregister filter");

done:
    FUNC_LEAVE_API(ret_value)
} /* end H5Zunregister() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__unregister
 *
 * Purpose:     Same as the public version except this one allows filters
 *               to be unset for predefined method numbers <H5Z_FILTER_RESERVED
 *
 * Return:      SUCCEED/FAIL
 *
 *-------------------------------------------------------------------------
 */
herr_t
H5Z__unregister(H5Z_filter_t filter_id)
{
    size_t       filter_index;        /* Local index variable for filter */
    H5Z_object_t object;              /* Object to pass to callbacks */
    herr_t       ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    assert(filter_id >= 0 && filter_id <= H5Z_FILTER_MAX);

    /* Is the filter already registered? */
    for (filter_index = 0; filter_index < H5Z_table_used_g; filter_index++)
        if (H5Z_table_g[filter_index].base.id == filter_id)
            break;

    /* Fail if filter not found */
    if (filter_index >= H5Z_table_used_g)
        HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "filter is not registered");

    /* Initialize the structure object for iteration */
    object.filter_id = filter_id;
    object.found     = false;
#ifdef H5_HAVE_PARALLEL
    object.sanity_checked = false;
#endif /* H5_HAVE_PARALLEL */

    /* Iterate through all opened datasets, returns a failure if any of them uses the filter */
    if (H5I_iterate(H5I_DATASET, H5Z__check_unregister_dset_cb, &object, false) < 0)
        HGOTO_ERROR(H5E_FILE, H5E_BADITER, FAIL, "iteration failed");

    if (object.found)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTRELEASE, FAIL,
                    "can't unregister filter because a dataset is still using it");

    /* Iterate through all opened groups, returns a failure if any of them uses the filter */
    if (H5I_iterate(H5I_GROUP, H5Z__check_unregister_group_cb, &object, false) < 0)
        HGOTO_ERROR(H5E_FILE, H5E_BADITER, FAIL, "iteration failed");

    if (object.found)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTRELEASE, FAIL,
                    "can't unregister filter because a group is still using it");

    /* Iterate through all opened files and flush them */
    if (H5I_iterate(H5I_FILE, H5Z__flush_file_cb, &object, false) < 0)
        HGOTO_ERROR(H5E_FILE, H5E_BADITER, FAIL, "iteration failed");

    /* Remove filter from table */
    /* Don't worry about shrinking table size (for now) */
    H5Z__entry_release(&H5Z_table_g[filter_index]);
    memmove(&H5Z_table_g[filter_index], &H5Z_table_g[filter_index + 1],
            sizeof(H5Z_entry_t) * ((H5Z_table_used_g - 1) - filter_index));
#ifdef H5Z_DEBUG
    memmove(&H5Z_stat_table_g[filter_index], &H5Z_stat_table_g[filter_index + 1],
            sizeof(H5Z_stats_t) * ((H5Z_table_used_g - 1) - filter_index));
#endif /* H5Z_DEBUG */
    H5Z_table_used_g--;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__unregister() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__check_unregister
 *
 * Purpose:     Check if an object uses the filter to be unregistered.
 *
 * Return:      true if the object uses the filter
 *              false if not
 *              NEGATIVE on error
 *
 *-------------------------------------------------------------------------
 */
static htri_t
H5Z__check_unregister(hid_t ocpl_id, H5Z_filter_t filter_id)
{
    H5P_genplist_t *plist;             /* Property list */
    htri_t          ret_value = false; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Get the plist structure of object creation */
    if (NULL == (plist = H5P_object_verify(ocpl_id, H5P_OBJECT_CREATE, true)))
        HGOTO_ERROR(H5E_PLINE, H5E_BADID, FAIL, "can't find object for ID");

    /* Check if the object creation property list uses the filter */
    if ((ret_value = H5P_filter_in_pline(plist, filter_id)) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't check filter in pipeline");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__check_unregister() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__check_unregister_group_cb
 *
 * Purpose:     The callback function for H5Z__unregister. It iterates
 *              through all opened objects.  If the object is a dataset
 *              or a group and it uses the filter to be unregistered, the
 *              function returns true.
 *
 * Return:      true if the object uses the filter
 *              false if not
 *              NEGATIVE on error
 *
 *-------------------------------------------------------------------------
 */
static int
H5Z__check_unregister_group_cb(void H5_ATTR_UNUSED *obj_ptr, hid_t obj_id, void *key)
{
    hid_t                 ocpl_id = -1;
    H5Z_object_t         *object  = (H5Z_object_t *)key;
    H5VL_object_t        *vol_obj;     /* Object for loc_id */
    H5VL_group_get_args_t vol_cb_args; /* Arguments to VOL callback */
    htri_t                filter_in_pline = false;
    int                   ret_value       = false; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Get the group creation property */
    if (NULL == (vol_obj = (H5VL_object_t *)H5I_object_verify(obj_id, H5I_GROUP)))
        HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, H5I_INVALID_HID, "invalid group identifier");

    /* Set up VOL callback arguments */
    vol_cb_args.op_type               = H5VL_GROUP_GET_GCPL;
    vol_cb_args.args.get_gcpl.gcpl_id = H5I_INVALID_HID;

    /* Get the group creation property list */
    if (H5VL_group_get(vol_obj, &vol_cb_args, H5P_DATASET_XFER_DEFAULT, H5_REQUEST_NULL) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, H5I_INVALID_HID, "unable to get group creation properties");

    if ((ocpl_id = vol_cb_args.args.get_gcpl.gcpl_id) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't get group creation property list");

    /* Check if the filter is in the group creation property list */
    if ((filter_in_pline = H5Z__check_unregister(ocpl_id, object->filter_id)) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't check filter in pipeline");

    /* H5I_iterate expects true to stop the loop over objects. Stop the loop and
     * let H5Z__unregister return failure.
     */
    if (filter_in_pline) {
        object->found = true;
        ret_value     = true;
    }

done:
    if (ocpl_id > 0)
        if (H5I_dec_app_ref(ocpl_id) < 0)
            HDONE_ERROR(H5E_PLINE, H5E_CANTDEC, FAIL, "can't release plist");

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__check_unregister_group_cb() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__check_unregister_dset_cb
 *
 * Purpose:     The callback function for H5Z__unregister. It iterates
 *              through all opened objects.  If the object is a dataset
 *              or a group and it uses the filter to be unregistered, the
 *              function returns true.
 *
 * Return:      true if the object uses the filter
 *              false if not
 *              NEGATIVE on error
 *
 *-------------------------------------------------------------------------
 */
static int
H5Z__check_unregister_dset_cb(void H5_ATTR_UNUSED *obj_ptr, hid_t obj_id, void *key)
{
    hid_t                   ocpl_id = -1;
    H5Z_object_t           *object  = (H5Z_object_t *)key;
    H5VL_object_t          *vol_obj;     /* Object for loc_id */
    H5VL_dataset_get_args_t vol_cb_args; /* Arguments to VOL callback */
    htri_t                  filter_in_pline = false;
    int                     ret_value       = false; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Get the dataset creation property */
    if (NULL == (vol_obj = (H5VL_object_t *)H5I_object_verify(obj_id, H5I_DATASET)))
        HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, H5I_INVALID_HID, "invalid dataset identifier");

    /* Set up VOL callback arguments */
    vol_cb_args.op_type               = H5VL_DATASET_GET_DCPL;
    vol_cb_args.args.get_dcpl.dcpl_id = H5I_INVALID_HID;

    /* Get the dataset creation property list */
    if (H5VL_dataset_get(vol_obj, &vol_cb_args, H5P_DATASET_XFER_DEFAULT, H5_REQUEST_NULL) < 0)
        HGOTO_ERROR(H5E_DATASET, H5E_CANTGET, H5I_INVALID_HID, "unable to get dataset creation properties");

    if ((ocpl_id = vol_cb_args.args.get_dcpl.dcpl_id) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't get dataset creation property list");

    /* Check if the filter is in the dataset creation property list */
    if ((filter_in_pline = H5Z__check_unregister(ocpl_id, object->filter_id)) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't check filter in pipeline");

    /* H5I_iterate expects true to stop the loop over objects. Stop the loop and
     * let H5Z__unregister return failure.
     */
    if (filter_in_pline) {
        object->found = true;
        ret_value     = true;
    }

done:
    if (ocpl_id > 0)
        if (H5I_dec_app_ref(ocpl_id) < 0)
            HDONE_ERROR(H5E_PLINE, H5E_CANTDEC, FAIL, "can't release plist");

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__check_unregister_dset_cb() */

/*-------------------------------------------------------------------------
 * Function:    H5Z__flush_file_cb
 *
 * Purpose:     The callback function for H5Z__unregister. It iterates
 *              through all opened files and flush them.
 *
 * Return:      NON-NEGATIVE if finishes flushing and moves on
 *              NEGATIVE if there is an error
 *-------------------------------------------------------------------------
 */
static int
H5Z__flush_file_cb(void H5_ATTR_UNUSED *obj_ptr, hid_t obj_id, void H5_ATTR_PARALLEL_USED *key)
{

#ifdef H5_HAVE_PARALLEL
    H5Z_object_t *object = (H5Z_object_t *)key;
#endif                                              /* H5_HAVE_PARALLEL */
    int                       ret_value = false;    /* Return value */
    H5VL_file_specific_args_t vol_cb_args_specific; /* Arguments to VOL callback */
    H5VL_object_t            *vol_obj;              /* File for file_id */
    H5VL_file_get_args_t      vol_cb_args;          /* Arguments to VOL callback */
    bool                      is_native_vol_obj = true;
    unsigned int              intent            = 0;

    FUNC_ENTER_PACKAGE

    /* Sanity checks */
    assert(key);

    /* Get the internal file structure */
    if (NULL == (vol_obj = (H5VL_object_t *)H5I_object(obj_id)))
        HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, FAIL, "invalid file identifier");

    /* Get intent */
    vol_cb_args.op_type               = H5VL_FILE_GET_INTENT;
    vol_cb_args.args.get_intent.flags = &intent;

    /* Get the flags */
    if (H5VL_file_get(vol_obj, &vol_cb_args, H5P_DATASET_XFER_DEFAULT, H5_REQUEST_NULL) < 0)
        HGOTO_ERROR(H5E_FILE, H5E_CANTGET, FAIL, "unable to get file's intent flags");

    if (H5VL_object_is_native(vol_obj, &is_native_vol_obj) < 0)
        HGOTO_ERROR(H5E_OHDR, H5E_CANTGET, H5I_INVALID_HID,
                    "can't determine if VOL object is native connector object");

    /* Do a global flush if the file is opened for write */
    if (H5F_ACC_RDWR & intent) {

#ifdef H5_HAVE_PARALLEL
        /* Checking MPI flag requires native VOL */
        if (is_native_vol_obj) {
            H5F_t *f = (H5F_t *)obj_ptr; /* File object for native VOL operation */

            /* Check if MPIO driver is used */
            if (H5F_HAS_FEATURE(f, H5FD_FEAT_HAS_MPI)) {

                /* Sanity check for collectively calling H5Zunregister, if requested */
                /* (Sanity check assumes that a barrier on one file's comm
                 *  is sufficient (i.e. that there aren't different comms for
                 *  different files).  -QAK, 2018/02/14)
                 */
                if (H5_coll_api_sanity_check_g && !object->sanity_checked) {
                    MPI_Comm mpi_comm; /* File's communicator */

                    /* Retrieve the file communicator */
                    if (H5F_mpi_retrieve_comm(obj_id, H5P_DEFAULT, &mpi_comm) < 0)
                        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't get MPI communicator");

                    /* Issue the barrier */
                    if (mpi_comm != MPI_COMM_NULL)
                        MPI_Barrier(mpi_comm);

                    /* Set the "sanity checked" flag */
                    object->sanity_checked = true;
                } /* end if */
            }     /* end if */
        }
#endif /* H5_HAVE_PARALLEL */

        /* Call the flush routine for mounted file hierarchies */
        vol_cb_args_specific.op_type             = H5VL_FILE_FLUSH;
        vol_cb_args_specific.args.flush.obj_type = H5I_FILE;
        vol_cb_args_specific.args.flush.scope    = H5F_SCOPE_GLOBAL;

        /* Flush the object */
        if (H5VL_file_specific(vol_obj, &vol_cb_args_specific, H5P_DATASET_XFER_DEFAULT, NULL) < 0)
            HGOTO_ERROR(H5E_FILE, H5E_CANTFLUSH, FAIL, "unable to flush file hierarchy");

    } /* end if */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__flush_file_cb() */

/*-------------------------------------------------------------------------
 * Function: H5Zfilter_avail
 *
 * Purpose:  Check if a filter is available
 *
 * Return:   Non-negative (true/false) on success/Negative on failure
 *-------------------------------------------------------------------------
 */
htri_t
H5Zfilter_avail(H5Z_filter_t id)
{
    htri_t ret_value = false; /* Return value */

    FUNC_ENTER_API(FAIL)

    /* Check args */
    if (id < 0 || id > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");

    if ((ret_value = H5Z_filter_avail(id)) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "unable to check the availability of the filter");

done:
    FUNC_LEAVE_API(ret_value)
} /* end H5Zfilter_avail() */

/*-------------------------------------------------------------------------
 * Function: H5Z_filter_avail
 *
 * Purpose:  Private function to check if a filter is available
 *
 * Return:   Non-negative (true/false) on success/Negative on failure
 *-------------------------------------------------------------------------
 */
htri_t
H5Z_filter_avail(H5Z_filter_t id)
{
    H5PL_key_t  key;                /* Key for finding a plugin     */
    const void *filter_info = NULL; /* Filter information           */
    size_t      i;                  /* Local index variable         */
    htri_t      ret_value = false;  /* Return value                 */

    FUNC_ENTER_NOAPI(FAIL)

    /* Is the filter already registered? */
    for (i = 0; i < H5Z_table_used_g; i++)
        if (H5Z_table_g[i].base.id == id)
            HGOTO_DONE(true);

    /* Search for plugin */
    key.id = (int)id;
    if (H5PL_load(H5PL_TYPE_FILTER, &key, &filter_info, false) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTLOAD, FAIL, "unable to search for filter plugin");

    /* If filter plugin was found, register it */
    if (filter_info) {
        if (H5Z__register_plugin(filter_info, id) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register loaded filter");
        HGOTO_DONE(true);
    } /* end if */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_filter_avail() */

/*-------------------------------------------------------------------------
 * Function: H5Z__user_set_local
 *
 * Purpose:  Calls the set_local callback of a filter that is not part of the
 *           library.  Such a callback can only update its cd_values with
 *           H5Pmodify_filter(), which drops the entry's configuration
 *           string, or fails if the filter requires one.  Here the new
 *           cd_values are derived from the string, so lift the requirement
 *           during the callback and keep the string.
 *
 * Return:   Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__user_set_local(const H5Z_entry_t *fentry, hid_t dcpl_id, hid_t type_id, hid_t space_id)
{
    H5P_genplist_t *plist = NULL;
    H5O_pline_t     pline;
    size_t          idx             = 0;
    char           *config          = NULL;
    bool            config_required = false;
    herr_t          status          = FAIL;
    herr_t          ret_value       = SUCCEED;

    FUNC_ENTER_PACKAGE

    /* There is no property list when the pipeline is a group's */
    if (dcpl_id != H5I_INVALID_HID) {
        if (NULL == (plist = (H5P_genplist_t *)H5I_object(dcpl_id)))
            HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, FAIL, "can't get dataset creation property list");
        if (H5P_peek(plist, H5O_CRT_PIPELINE_NAME, &pline) < 0)
            HGOTO_ERROR(H5E_PLIST, H5E_CANTGET, FAIL, "can't get pipeline");

        /* H5Pmodify_filter() changes the first entry with a matching ID */
        for (idx = 0; idx < pline.nused; idx++)
            if (pline.filter[idx].id == fentry->base.id)
                break;
        if (idx < pline.nused && pline.filter[idx].config) {
            if (NULL == (config = H5MM_strdup(pline.filter[idx].config)))
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "can't copy filter configuration string");
            config_required                   = pline.filter[idx].config_required;
            pline.filter[idx].config_required = false;
        }
    }

    /* Prepare & restore library for user callback */
    H5_BEFORE_USER_CB(FAIL)
        {
            status = (fentry->base.set_local)(dcpl_id, type_id, space_id);
        }
    H5_AFTER_USER_CB(FAIL)

    if (config) {
        /* The callback may have replaced the pipeline */
        if (H5P_peek(plist, H5O_CRT_PIPELINE_NAME, &pline) < 0)
            HGOTO_ERROR(H5E_PLIST, H5E_CANTGET, FAIL, "can't get pipeline");
        if (idx < pline.nused && pline.filter[idx].id == fentry->base.id) {
            if (NULL == pline.filter[idx].config) {
                pline.filter[idx].config = config;
                config                   = NULL;
            }
            if (config_required)
                pline.filter[idx].config_required = true;
        }
    }

    if (status < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_SETLOCAL, FAIL, "error during user callback");

done:
    H5MM_xfree(config);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__user_set_local() */

/*-------------------------------------------------------------------------
 * Function: H5Z__prelude_callback
 *
 * Purpose:  Makes a dataset creation "prelude" callback for the "can_apply"
 *           or "set_local" routines.
 *
 * Return:   Non-negative on success/Negative on failure
 *
 * Notes:    The chunk dimensions are used to create a dataspace, instead
 *           of passing in the dataset's dataspace, since the chunk
 *           dimensions are what the I/O filter will actually see
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__prelude_callback(const H5O_pline_t *pline, hid_t dcpl_id, hid_t type_id, hid_t space_id,
                      unsigned *universal_filter_mask /*in,out*/, H5Z_prelude_type_t prelude_type)
{
    H5Z_entry_t *fentry;           /* Individual filter information */
    size_t       u;                /* Local index variable */
    htri_t       ret_value = true; /* Return value */

    FUNC_ENTER_PACKAGE

    assert(pline->nused > 0);
    assert(prelude_type != H5Z_PRELUDE_CAN_APPLY || !universal_filter_mask || *universal_filter_mask == 0);

    /* Iterate over filters */
    for (u = 0; u < pline->nused; u++) {
        /* Get filter information, ignoring failure from optional filters */
        if (H5Z_find_entry(pline->filter[u].flags & H5Z_FLAG_OPTIONAL, pline->filter[u].id, &fentry) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "required filter was not located");
        if (fentry) {
            /* Make correct callback */
            switch (prelude_type) {
                case H5Z_PRELUDE_CAN_APPLY:
                    /* Check if filter is configured to be able to encode */
                    if (!fentry->base.encoder_present)
                        HGOTO_ERROR(H5E_PLINE, H5E_NOENCODER, FAIL,
                                    "Filter present but encoding is disabled.");

                    /* Check if there is a "can apply" callback */
                    if (fentry->base.can_apply) {
                        htri_t status;

                        /* Don't prepare for a user callback if this is an internal filter */
                        if (fentry->base.id < H5Z_FILTER_RESERVED)
                            /* Make callback to filter's "can apply" function */
                            status = (fentry->base.can_apply)(dcpl_id, type_id, space_id);
                        else {
                            /* Prepare & restore library for user callback */
                            H5_BEFORE_USER_CB(FAIL)
                                {
                                    /* Make callback to filter's "can apply" function */
                                    status = (fentry->base.can_apply)(dcpl_id, type_id, space_id);
                                }
                            H5_AFTER_USER_CB(FAIL)
                        }

                        /* Indicate error during filter callback */
                        if (status < 0)
                            HGOTO_ERROR(H5E_PLINE, H5E_CANAPPLY, FAIL, "error during user callback");

                        /* Indicate filter can't apply to this combination of parameters.
                         * If the filter is NOT optional, returns failure. */
                        if (status == false) {
                            if (!(pline->filter[u].flags & H5Z_FLAG_OPTIONAL))
                                HGOTO_ERROR(H5E_PLINE, H5E_CANAPPLY, FAIL,
                                            "filter parameters not appropriate");

                            /* Add filter to universal filter mask */
                            if (universal_filter_mask)
                                *universal_filter_mask |= (unsigned)1 << u;
                        }
                    } /* end if */
                    break;

                case H5Z_PRELUDE_SET_LOCAL:
                    /* Check if there is a "set local" callback, and if this filter is disabled by the mask */
                    if (fentry->base.set_local &&
                        (!universal_filter_mask || !(*universal_filter_mask & ((unsigned)1 << u)))) {
                        herr_t status;

                        /* Don't prepare for a user callback if this is an internal filter */
                        if (fentry->base.id < H5Z_FILTER_RESERVED)
                            /* Make callback to filter's "set local" function */
                            status = (fentry->base.set_local)(dcpl_id, type_id, space_id);
                        else
                            status = H5Z__user_set_local(fentry, dcpl_id, type_id, space_id);

                        /* Indicate error during filter callback */
                        if (status < 0)
                            HGOTO_ERROR(H5E_PLINE, H5E_SETLOCAL, FAIL, "error during user callback");
                    } /* end if */
                    break;

                default:
                    assert("invalid prelude type" && 0);
            } /* end switch */
        }     /* end else */
    }         /* end for */

done:

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__prelude_callback() */

/*-------------------------------------------------------------------------
 * Function: H5Z__prepare_prelude_callback_dcpl
 *
 * Purpose:  Prepares to make a dataset creation "prelude" callback
 *           for the "can_apply" or "set_local" routines.
 *
 * Return:   Non-negative on success/Negative on failure
 *
 * Notes:    The chunk dimensions are used to create a dataspace, instead
 *           of passing in the dataset's dataspace, since the chunk
 *           dimensions are what the I/O filter will actually see
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__prepare_prelude_callback_dcpl(hid_t dcpl_id, hid_t type_id, unsigned *universal_filter_mask /*in,out*/,
                                   H5Z_prelude_type_t prelude_type)
{
    hid_t         space_id    = -1;      /* ID for dataspace describing chunk */
    H5O_layout_t *dcpl_layout = NULL;    /* Dataset's layout information */
    herr_t        ret_value   = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    assert(H5I_GENPROP_LST == H5I_get_type(dcpl_id));
    assert(H5I_DATATYPE == H5I_get_type(type_id));

    /* Check if the property list is non-default */
    if (dcpl_id != H5P_DATASET_CREATE_DEFAULT) {
        H5P_genplist_t *dc_plist; /* Dataset creation property list object */

        /* Get memory for the layout */
        if (NULL == (dcpl_layout = (H5O_layout_t *)H5MM_calloc(sizeof(H5O_layout_t))))
            HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "unable to allocate dcpl layout buffer");

        /* Get dataset creation property list object */
        if (NULL == (dc_plist = (H5P_genplist_t *)H5I_object(dcpl_id)))
            HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, FAIL, "can't get dataset creation property list");

        /* Peek at the layout information */
        if (H5P_peek(dc_plist, H5D_CRT_LAYOUT_NAME, dcpl_layout) < 0)
            HGOTO_ERROR(H5E_PLIST, H5E_CANTGET, FAIL, "can't retrieve layout");

        /* Check if the dataset is chunked */
        if (H5D_CHUNKED == dcpl_layout->type) {
            H5O_pline_t dcpl_pline; /* Object's I/O pipeline information */

            /* Get I/O pipeline information */
            if (H5P_peek(dc_plist, H5O_CRT_PIPELINE_NAME, &dcpl_pline) < 0)
                HGOTO_ERROR(H5E_PLIST, H5E_CANTGET, FAIL, "can't retrieve pipeline filter");

            /* Check if the chunks have filters */
            if (dcpl_pline.nused > 0) {
                hsize_t chunk_dims[H5O_LAYOUT_NDIMS]; /* Size of chunk dimensions */
                H5S_t  *space;                        /* Dataspace describing chunk */
                size_t  u;                            /* Local index variable */

                /* Create a dataspace for a chunk & set the extent */
                for (u = 0; u < dcpl_layout->u.chunk.ndims; u++)
                    chunk_dims[u] = dcpl_layout->u.chunk.dim[u];
                if (NULL == (space = H5S_create_simple(dcpl_layout->u.chunk.ndims, chunk_dims, NULL)))
                    HGOTO_ERROR(H5E_DATASPACE, H5E_CANTCREATE, FAIL, "can't create simple dataspace");

                /* Get ID for dataspace to pass to filter routines */
                if ((space_id = H5I_register(H5I_DATASPACE, space, false)) < 0) {
                    (void)H5S_close(space);
                    HGOTO_ERROR(H5E_ID, H5E_CANTREGISTER, FAIL, "unable to register dataspace ID");
                }

                /* Make the callbacks */
                if (H5Z__prelude_callback(&dcpl_pline, dcpl_id, type_id, space_id, universal_filter_mask,
                                          prelude_type) < 0)
                    HGOTO_ERROR(H5E_PLINE, H5E_CANAPPLY, FAIL, "unable to apply filter");
            }
        }
    }

done:
    if (space_id > 0 && H5I_dec_ref(space_id) < 0)
        HDONE_ERROR(H5E_PLINE, H5E_CANTRELEASE, FAIL, "unable to close dataspace");

    if (dcpl_layout)
        dcpl_layout = (H5O_layout_t *)H5MM_xfree(dcpl_layout);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__prepare_prelude_callback_dcpl() */

/*-------------------------------------------------------------------------
 * Function: H5Z_can_apply
 *
 * Purpose:  Checks if all the filters defined in the dataset creation
 *           property list can be applied to a particular combination of
 *           datatype and dataspace for a dataset.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *
 * Notes:    The chunk dimensions are used to create a dataspace, instead
 *           of passing in the dataset's dataspace, since the chunk
 *           dimensions are what the I/O filter will actually see
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_can_apply(hid_t dcpl_id, hid_t type_id, unsigned *universal_filter_mask /*out*/)
{
    unsigned tmp_ufm   = 0;
    herr_t   ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(universal_filter_mask);

    /* Make "can apply" callbacks for filters in pipeline */
    if (H5Z__prepare_prelude_callback_dcpl(dcpl_id, type_id, &tmp_ufm, H5Z_PRELUDE_CAN_APPLY) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANAPPLY, FAIL, "unable to apply filter");

    /* Set universal_filter_mask */
    *universal_filter_mask = tmp_ufm;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_can_apply() */

/*-------------------------------------------------------------------------
 * Function: H5Z_set_local
 *
 * Purpose:  Makes callbacks to modify dataset creation list property
 *           settings for filters on a new dataset, based on the datatype
 *           and dataspace of that dataset (chunk).
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *
 * Notes:    The chunk dimensions are used to create a dataspace, instead
 *           of passing in the dataset's dataspace, since the chunk
 *           dimensions are what the I/O filter will actually see
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_set_local(hid_t dcpl_id, hid_t type_id, unsigned universal_filter_mask /*in*/)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    /* Make "set local" callbacks for filters in pipeline */
    if (H5Z__prepare_prelude_callback_dcpl(dcpl_id, type_id, &universal_filter_mask, H5Z_PRELUDE_SET_LOCAL) <
        0)
        HGOTO_ERROR(H5E_PLINE, H5E_SETLOCAL, FAIL, "local filter parameters not set");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_set_local() */

/*-------------------------------------------------------------------------
 * Function: H5Z_can_apply_direct
 *
 * Purpose:  Checks if all the filters defined in the pipeline can be
 *           applied to an opaque byte stream (currently only a group).
 *           The pipeline is assumed to have at least one filter.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_can_apply_direct(const H5O_pline_t *pline, unsigned *universal_filter_mask /*out*/)
{
    unsigned tmp_ufm   = 0;
    herr_t   ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(pline && pline->nused > 0);
    assert(universal_filter_mask);

    /* Make "can apply" callbacks for filters in pipeline */
    if (H5Z__prelude_callback(pline, (hid_t)-1, (hid_t)-1, (hid_t)-1, &tmp_ufm, H5Z_PRELUDE_CAN_APPLY) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANAPPLY, FAIL, "unable to apply filter");

    /* Set universal_filter_mask */
    *universal_filter_mask = tmp_ufm;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_can_apply_direct() */

/*-------------------------------------------------------------------------
 * Function: H5Z_set_local_direct
 *
 * Purpose:  Makes callbacks to modify local settings for filters on a
 *           new opaque object.  The pipeline is assumed to have at
 *           least one filter.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *
 * Notes:    This callback will almost certainly not do anything
 *           useful, other than to make certain that the filter will
 *           accept opaque data.
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_set_local_direct(const H5O_pline_t *pline, unsigned universal_filter_mask /*in*/)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(pline->nused > 0);

    /* Make "set local" callbacks for filters in pipeline */
    if (H5Z__prelude_callback(pline, (hid_t)-1, (hid_t)-1, (hid_t)-1, &universal_filter_mask,
                              H5Z_PRELUDE_SET_LOCAL) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_SETLOCAL, FAIL, "local filter parameters not set");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_set_local_direct() */

/*-------------------------------------------------------------------------
 * Function: H5Z_ignore_filters
 *
 * Purpose:  Determine whether filters can be ignored.
 *
 * Description:
 *      When the filters are optional (i.e., H5Z_FLAG_OPTIONAL is provided),
 *      if any of the following conditions is met, the filters will be ignored:
 *          - dataspace is either H5S_NULL or H5S_SCALAR
 *      However, if any of these conditions exists and a filter is not
 *      optional, the function will produce an error.
 *      This function runs before the can_apply callback of the filters and
 *      its negated return value is effectively OR'ed to the return value
 *      of can_apply.
 *
 * Return:   Non-negative(true/false) on success
 *           Negative on failure
 *
 *-------------------------------------------------------------------------
 */
htri_t
H5Z_ignore_filters(hid_t dcpl_id, const H5S_t *space)
{
    H5P_genplist_t *dc_plist;          /* Dataset creation property list object */
    H5O_pline_t     pline;             /* Object's I/O pipeline information */
    H5S_class_t     space_class;       /* To check class of space */
    htri_t          ret_value = false; /* true for ignoring filters */

    FUNC_ENTER_NOAPI(FAIL)

    if (NULL == (dc_plist = (H5P_genplist_t *)H5I_object(dcpl_id)))
        HGOTO_ERROR(H5E_ARGS, H5E_BADTYPE, FAIL, "can't get dataset creation property list");

    /* Get pipeline information */
    if (H5P_peek(dc_plist, H5O_CRT_PIPELINE_NAME, &pline) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't retrieve pipeline filter");

    /* Get datatype and dataspace classes for quick access */
    space_class = H5S_GET_EXTENT_TYPE(space);

    /* When these conditions occur, if there are required filters in pline,
       then report a failure, otherwise, set flag that they can be ignored */
    if (space_class == H5S_NULL || space_class == H5S_SCALAR) {
        size_t ii;
        if (pline.nused > 0) {
            for (ii = 0; ii < pline.nused; ii++) {
                if (!(pline.filter[ii].flags & H5Z_FLAG_OPTIONAL))
                    HGOTO_ERROR(H5E_PLINE, H5E_CANTFILTER, FAIL, "not suitable for filters");
            }

            /* All filters are optional, we can ignore them */
            ret_value = true;
        }
    } /* bad for filters */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_ignore_filters() */

/*-------------------------------------------------------------------------
 * Function: H5Z_modify
 *
 * Purpose:  Modify filter parameters for specified pipeline.
 *
 *           KEEP_CONFIG keeps the stored parameter string; set_local
 *           callbacks pass true since they only specialize cd_values for
 *           a dataset.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_modify(const H5O_pline_t *pline, H5Z_filter_t filter, unsigned flags, size_t cd_nelmts, bool keep_config,
           const unsigned int cd_values[/*cd_nelmts*/])
{
    size_t idx;                 /* Index of filter in pipeline */
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(pline);
    assert(filter >= 0 && filter <= H5Z_FILTER_MAX);
    assert(0 == (flags & ~((unsigned)H5Z_FLAG_DEFMASK)));
    assert(0 == cd_nelmts || cd_values);

    /* Locate the filter in the pipeline */
    for (idx = 0; idx < pline->nused; idx++)
        if (pline->filter[idx].id == filter)
            break;

    /* Check if the filter was not already in the pipeline */
    if (idx >= pline->nused)
        HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "filter not in pipeline");

    /* The filter reads its configuration string at execution time, so a raw
     * cd_values edit cannot replace or clear it */
    if (!keep_config && pline->filter[idx].config_required)
        HGOTO_ERROR(H5E_PLINE, H5E_UNSUPPORTED, FAIL,
                    "configuration is required by the filter; modify it with a configuration string");

    /* Change parameters for filter */
    pline->filter[idx].flags     = flags;
    pline->filter[idx].cd_nelmts = cd_nelmts;

    if (!keep_config) {
        pline->filter[idx].config = (char *)H5MM_xfree(pline->filter[idx].config);
        if (pline->filter[idx].config_parsed) {
            H5Z_config_close(pline->filter[idx].config_parsed);
            pline->filter[idx].config_parsed = NULL;
        }
    }

    /* Free any existing parameters */
    if (pline->filter[idx].cd_values != NULL && pline->filter[idx].cd_values != pline->filter[idx]._cd_values)
        H5MM_xfree(pline->filter[idx].cd_values);

    /* Set parameters */
    if (cd_nelmts > 0) {
        size_t i; /* Local index variable */

        /* Allocate memory or point at internal buffer */
        if (cd_nelmts > H5Z_COMMON_CD_VALUES) {
            pline->filter[idx].cd_values = (unsigned *)H5MM_malloc(cd_nelmts * sizeof(unsigned));
            if (NULL == pline->filter[idx].cd_values)
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL,
                            "memory allocation failed for filter parameters");
        } /* end if */
        else
            pline->filter[idx].cd_values = pline->filter[idx]._cd_values;

        /* Copy client data values */
        for (i = 0; i < cd_nelmts; i++)
            pline->filter[idx].cd_values[i] = cd_values[i];
    } /* end if */
    else
        pline->filter[idx].cd_values = NULL;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_modify() */

/*-------------------------------------------------------------------------
 * Function: H5Z_append
 *
 * Purpose:  Append another filter to the specified pipeline.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_append(H5O_pline_t *pline, H5Z_filter_t filter, unsigned flags, size_t cd_nelmts,
           const unsigned int cd_values[/*cd_nelmts*/])
{
    size_t idx;
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(pline);
    assert(filter >= 0 && filter <= H5Z_FILTER_MAX);
    assert(0 == (flags & ~((unsigned)H5Z_FLAG_DEFMASK)));
    assert(0 == cd_nelmts || cd_values);

    /*
     * Check filter limit.  We do it here for early warnings although we may
     * decide to relax this restriction in the future.
     */
    if (pline->nused >= H5Z_MAX_NFILTERS)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "too many filters in pipeline");

    /* Check for freshly allocated filter pipeline */
    if (pline->version == 0)
        pline->version = H5O_PLINE_VERSION_1;

    /* Allocate additional space in the pipeline if it's full */
    if (pline->nused >= pline->nalloc) {
        H5O_pline_t        x;
        H5Z_filter_info_t *fix; /* Array whose internal pointers to restore */
        size_t             n;

        /* Each filter's data and name may be stored internally or may be
         * a separate block of memory.
         * For each filter, if cd_values points to the internal array
         * _cd_values, or name to _name, the pointer will need to be updated
         * when the filter struct is reallocated.  Set these pointers to ~NULL
         * so that we can reset them after reallocating the filters array.
         */
        for (n = 0; n < pline->nalloc; ++n) {
            if (pline->filter[n].cd_values == pline->filter[n]._cd_values)
                pline->filter[n].cd_values = (unsigned *)((void *)~((size_t)NULL));
            if (pline->filter[n].name == pline->filter[n]._name)
                pline->filter[n].name = (char *)((void *)~((size_t)NULL));
        }

        x.nalloc = MAX(H5Z_MAX_NFILTERS, 2 * pline->nalloc);
        x.filter = (H5Z_filter_info_t *)H5MM_realloc(pline->filter, x.nalloc * sizeof(x.filter[0]));

        /* Fix pointers in previous filters that need to point to their own
         *      internal data, in the old array if the reallocation failed.
         */
        fix = x.filter ? x.filter : pline->filter;
        for (n = 0; n < pline->nalloc; ++n) {
            if (fix[n].cd_values == (void *)~((size_t)NULL))
                fix[n].cd_values = fix[n]._cd_values;
            if (fix[n].name == (void *)~((size_t)NULL))
                fix[n].name = fix[n]._name;
        }
        if (NULL == x.filter)
            HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed for filter pipeline");

        /* Point to newly allocated buffer */
        pline->nalloc = x.nalloc;
        pline->filter = x.filter;
    } /* end if */

    /* Add the new filter to the pipeline.  A NULL name is resolved from the
     * registered filter class when the pipeline is encoded or queried
     * (H5O__pline_encode, H5P__get_filter). */
    idx                                = pline->nused;
    pline->filter[idx].id              = filter;
    pline->filter[idx].flags           = flags;
    pline->filter[idx].name            = NULL;
    pline->filter[idx].cd_nelmts       = cd_nelmts;
    pline->filter[idx].config          = NULL;
    pline->filter[idx].config_required = false;
    pline->filter[idx].config_parsed   = NULL;
    if (cd_nelmts > 0) {
        size_t i; /* Local index variable */

        /* Allocate memory or point at internal buffer */
        if (cd_nelmts > H5Z_COMMON_CD_VALUES) {
            pline->filter[idx].cd_values = (unsigned *)H5MM_malloc(cd_nelmts * sizeof(unsigned));
            if (NULL == pline->filter[idx].cd_values)
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed for filter");
        } /* end if */
        else
            pline->filter[idx].cd_values = pline->filter[idx]._cd_values;

        /* Copy client data values */
        for (i = 0; i < cd_nelmts; i++)
            pline->filter[idx].cd_values[i] = cd_values[i];
    } /* end if */
    else
        pline->filter[idx].cd_values = NULL;

    pline->nused++;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_append() */

/*-------------------------------------------------------------------------
 * Function: H5Z__find_idx
 *
 * Purpose:  Given a filter ID return the offset in the global array
 *           that holds all the registered filters.
 *
 *           This function is threadsafe, as long as there are no threads
 *           modifying the table.
 *
 * Return:   Success:    Non-negative index of entry in global filter table.
 *           Failure:    Negative
 *-------------------------------------------------------------------------
 */
static int
H5Z__find_idx(H5Z_filter_t id)
{
    size_t i;                /* Local index variable */
    int    ret_value = FAIL; /* Return value */

    FUNC_ENTER_PACKAGE_NOERR

    for (i = 0; i < H5Z_table_used_g; i++)
        if (H5Z_table_g[i].base.id == id)
            HGOTO_DONE((int)i);

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__find_idx() */

/*-------------------------------------------------------------------------
 * Function: H5Z_find_entry
 *
 * Purpose:  Given a filter ID return a pointer to its filter table entry.
 *           For a class4 filter, entry->base.filter is NULL and the filter
 *           callback is entry->filter2.
 *
 * Return:   Non-negative on success / Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_find_entry(bool attempt, H5Z_filter_t id, H5Z_entry_t **entry)
{
    int    idx;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_NOAPI(FAIL)

    if ((idx = H5Z__find_idx(id)) < 0) {
        *entry = NULL;
        if (!attempt)
            HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "required filter %d is not registered", id);
    }
    else
        *entry = H5Z_table_g + idx;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* H5Z_find_entry() */

/*-------------------------------------------------------------------------
 * Function: H5Z__find_idx_load
 *
 * Purpose:  Given a filter ID return the offset in the global array
 *           that holds all the registered filters. Loads the filter from
 *           the plugin layer if necessary.
 *
 * Return:   Success:    Non-negative index of entry in global filter table.
 *                       H5Z_FIND_NOT_FOUND if not found.
 *           Failure:    FAIL (-1)
 *-------------------------------------------------------------------------
 */
static int
H5Z__find_idx_load(const H5Z_filter_info_t *filter, bool required)
{
    int fclass_idx;       /* Index of filter class in global table */
    int ret_value = FAIL; /* Return value */

    FUNC_ENTER_PACKAGE

    /* If the filter isn't registered and the application doesn't
     * indicate no plugin through HDF5_PRELOAD_PLUG (using the symbol "::"),
     * try to load it dynamically and register it.  Otherwise, return failure
     */
    if ((fclass_idx = H5Z__find_idx(filter->id)) < 0) {
        H5PL_key_t  key;
        const void *filter_info = NULL;
        bool        not_found   = false;

#ifdef H5_HAVE_THREADS
        /* It should be impossible to get here if we're currently concurrent - all filters should be loaded by
         * H5Z_no_filters_reenter_h5() before entering an internally concurrent section of code */
        assert(!H5TS_currently_concurrent_g);
#endif /* H5_HAVE_THREADS */

        /* Try loading the filter */
        key.id = (int)(filter->id);
        if (H5PL_load(H5PL_TYPE_FILTER, &key, &filter_info, required) < 0) {
            /* Issue error on failure but don't end yet - let this function print the informative error
             * message in the not_found section */
            HDONE_ERROR(H5E_PLINE, H5E_CANTLOAD, FAIL, "unable to search for filter plugin");
            assert(!filter_info);
        }

        /* If we found the filter plugin, register it and get its index */
        if (filter_info) {
            /* Register the filter we loaded */
            if (H5Z__register_plugin(filter_info, filter->id) < 0)
                HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "unable to register filter");

            /* Search in the table of registered filters again to find the dynamic filter just loaded
             * and registered */
            if ((fclass_idx = H5Z__find_idx(filter->id)) < 0)
                not_found = true;
        }
        else
            not_found = true;

        /* Check for error */
        if (not_found) {
            /* Throw error if the filters are required, otherwise return not found */
            if (required) {
                /* Print out the filter name to give more info.  But the name is optional for
                 * the filter */
                if (filter->name)
                    HGOTO_ERROR(H5E_PLINE, H5E_READERROR, FAIL, "required filter '%s' is not registered",
                                filter->name);
                else
                    HGOTO_ERROR(H5E_PLINE, H5E_READERROR, FAIL,
                                "required filter (name unavailable) is not registered");
            }
            else
                fclass_idx = H5Z_FIND_NOT_FOUND;
        }
    } /* end if */

    /* Set return value */
    assert((fclass_idx >= 0) || (fclass_idx == H5Z_FIND_NOT_FOUND));
    ret_value = fclass_idx;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__find_idx_load() */

/*-------------------------------------------------------------------------
 * Function: H5Z__prepare_config
 *
 * Purpose:  For a filter class that sets H5Z_FEAT_FILTER_CONFIG, parse the
 *           entry's configuration string, if it has one and it has not been
 *           parsed yet, and cache the result on the entry for
 *           H5Z__call_filter().  Such filters are never run concurrently
 *           (they cannot also set H5Z_FEAT_FILTER_NO_H5_CALLS), so filling
 *           the cache here needs no lock.
 *
 * Return:   Non-negative on success / Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5Z__prepare_config(const H5Z_entry_t *entry, const H5Z_filter_info_t *filter)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    /* The flag is defined only for class4 filters (those with filter2) */
    if (entry->filter2 && (entry->base.feature_flags & H5Z_FEAT_FILTER_CONFIG) && filter->config &&
        !filter->config_parsed) {
        H5Z_filter_info_t *mutable_filter;

        /* The parsed string is a cache derived from the const entry */
        H5_WARN_CAST_AWAY_CONST_OFF
        mutable_filter = (H5Z_filter_info_t *)filter;
        H5_WARN_CAST_AWAY_CONST_ON

        if (NULL == (mutable_filter->config_parsed = H5Z_config_parse(filter->config)))
            HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "can't parse filter configuration string");
    }

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__prepare_config() */

/*-------------------------------------------------------------------------
 * Function: H5Zctx_get_config
 *
 * Purpose:  Return the parsed configuration of the pipeline entry a filter
 *           callback is running for, or NULL.  Takes no lock and pushes no
 *           error, so it is safe inside a filter callback.
 *
 * Return:   Parsed configuration, or NULL
 *-------------------------------------------------------------------------
 */
const H5Z_config_t *
H5Zctx_get_config(const H5Z_filter_ctx_t *ctx)
{
    const H5Z_config_t *ret_value = NULL;

    FUNC_ENTER_API_NOINIT_NOERR_NOLOCK

    if (ctx)
        ret_value = ctx->config;

    FUNC_LEAVE_API_NOERR_NOLOCK(ret_value)
} /* end H5Zctx_get_config() */

/*-------------------------------------------------------------------------
 * Function: H5Z__call_filter
 *
 * Purpose:  Call a filter's callback: the H5Z_func2_t of a class4 filter,
 *           or the H5Z_func_t of an older one.
 *
 * Return:   The callback's return value
 *-------------------------------------------------------------------------
 */
static size_t
H5Z__call_filter(const H5Z_entry_t *entry, unsigned flags, const H5Z_filter_info_t *filter, hid_t dxpl_id,
                 size_t ndims, const hsize_t *scaled, size_t nbytes, size_t *buf_size, void **buf)
{
    size_t ret_value = 0;

    FUNC_ENTER_PACKAGE_NOERR

    assert((scaled == NULL) == (ndims == 0));

    if (entry->filter2) {
        H5Z_filter_ctx_t ctx;

        /* H5Z__prepare_config() parsed the string before the call */
        ctx.config = (entry->base.feature_flags & H5Z_FEAT_FILTER_CONFIG) ? filter->config_parsed : NULL;
        ret_value  = (entry->filter2)(flags, filter->cd_nelmts, filter->cd_values, &ctx, dxpl_id, ndims,
                                     scaled, nbytes, buf_size, buf);
    }
    else
        ret_value = (entry->base.filter)(flags, filter->cd_nelmts, filter->cd_values, nbytes, buf_size, buf);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z__call_filter() */

/*-------------------------------------------------------------------------
 * Function: H5Z_pipeline
 *
 * Purpose:  Process data through the filter pipeline.  The FLAGS argument
 *           is the filter invocation flags (definition flags come from
 *           the PLINE->filter[].flags).  The filters are processed in
 *           definition order unless the H5Z_FLAG_REVERSE is set.  The
 *           FILTER_MASK is a bit-mask to indicate which filters to skip
 *           and on exit will indicate which filters failed.  Each
 *           filter has an index number in the pipeline and that index
 *           number is the filter's bit in the FILTER_MASK.  NBYTES is the
 *           number of bytes of data to filter and on exit should be the
 *           number of resulting bytes while BUF_SIZE holds the total
 *           allocated size of the buffer, which is pointed to BUF.
 *
 *           If the buffer must grow during processing of the pipeline
 *           then the pipeline function should free the original buffer
 *           and return a fresh buffer, adjusting BUF_SIZE accordingly.
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_pipeline(const H5O_pline_t *pline, unsigned flags, hid_t dxpl_id, size_t ndims, const hsize_t *scaled,
             unsigned *filter_mask /*in,out*/, H5Z_EDC_t edc_read, H5Z_cb_t cb_struct,
             size_t *nbytes /*in,out*/, size_t *buf_size /*in,out*/, void **buf /*in,out*/)
{
    size_t       idx;
    size_t       new_nbytes;
    int          fclass_idx;    /* Index of filter class in global table */
    H5Z_entry_t *fclass = NULL; /* Filter class pointer */
#ifdef H5Z_DEBUG
    H5Z_stats_t  *fstats = NULL; /* Filter stats pointer */
    H5_timer_t    timer;         /* Timer for filter operations */
    H5_timevals_t times;         /* Elapsed time for each operation */
#endif
    unsigned failed = 0;
    unsigned tmp_flags;
#ifdef H5_HAVE_THREADS
    bool mutex_held = false;
#endif /* H5_HAVE_THREADS */
    size_t i;
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(0 == (flags & ~((unsigned)H5Z_FLAG_INVMASK)));
    assert(filter_mask);
    assert(nbytes && *nbytes > 0);
    assert(buf_size && *buf_size > 0);
    assert(buf && *buf);
    assert(!pline || pline->nused <= H5Z_MAX_NFILTERS);

    /* clang-format off */

#ifdef H5Z_DEBUG
    H5_timer_init(&timer);
#endif
    if (pline && (flags & H5Z_FLAG_REVERSE)) { /* Read */
        for (i = pline->nused; i > 0; --i) {
            idx = i - 1;
            if (*filter_mask & ((unsigned)1 << idx)) {
                failed |= (unsigned)1 << idx;
                continue; /* filter excluded */
            }

            /* Load the filter */
            if ((fclass_idx = H5Z__find_idx_load(&(pline->filter[idx]), true)) < 0)
                HGOTO_ERROR(H5E_PLINE, H5E_CANTLOAD, FAIL, "can't load filter");

            fclass = &H5Z_table_g[fclass_idx];

            /* Parse the configuration of a filter that reads it at execution time */
            if (H5Z__prepare_config(fclass, &pline->filter[idx]) < 0)
                HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "can't parse filter configuration string");

#ifdef H5Z_DEBUG
            fstats = &H5Z_stat_table_g[fclass_idx];
            H5_timer_start(&timer);
#endif

            tmp_flags = flags | (pline->filter[idx].flags);
            tmp_flags |= (edc_read == H5Z_DISABLE_EDC) ? H5Z_FLAG_SKIP_EDC : 0;

#ifdef H5_HAVE_THREADS
            /* We should never enter an internally concurrent section if any filters re-enter HDF5 */
            assert(!H5TS_currently_concurrent_g || (fclass->base.feature_flags & H5Z_FEAT_FILTER_NO_H5_CALLS));

            /* If we're using concurrent threads and the filter is not threadsafe or calls the HDF5 library, lock the internal mutex */
            if (H5TS_currently_concurrent_g && !(fclass->base.feature_flags & H5Z_FEAT_FILTER_THREADSAFE)) {
                if (H5_UNLIKELY(H5TS_internal_lock() < 0))
                    HGOTO_ERROR(H5E_PLINE, H5E_CANTLOCK, FAIL, "can't lock internal mutex");
                mutex_held = true;
            }
#endif /* H5_HAVE_THREADS */

            /* Pause errors if there's a callback defined */
            if (cb_struct.func)
                H5E_PAUSE_ERRORS

            {
                /* Don't prepare for a user callback if this is an internal filter */
                if (fclass->base.id < H5Z_FILTER_RESERVED)
                    new_nbytes = H5Z__call_filter(fclass, tmp_flags, &pline->filter[idx], dxpl_id, ndims,
                                                  scaled, *nbytes, buf_size, buf);
                else {
                    /* Prepare & restore library for user callback */
                    H5_BEFORE_USER_CB(FAIL)
                        {
                            new_nbytes = H5Z__call_filter(fclass, tmp_flags, &pline->filter[idx], dxpl_id,
                                                          ndims, scaled, *nbytes, buf_size, buf);
                        }
                    H5_AFTER_USER_CB(FAIL)
                }
            }

            if (cb_struct.func)
                H5E_RESUME_ERRORS

#ifdef H5_HAVE_THREADS
            /* Unlock the internal mutex */
            if (mutex_held) {
                assert(H5TS_currently_concurrent_g && !(fclass->base.feature_flags & H5Z_FEAT_FILTER_THREADSAFE));
                if (H5_UNLIKELY(H5TS_internal_unlock() < 0))
                    HGOTO_ERROR(H5E_PLINE, H5E_CANTUNLOCK, FAIL, "can't unlock internal mutex");
                mutex_held = false;
            }
            assert(!mutex_held);
#endif /* H5_HAVE_THREADS */

#ifdef H5Z_DEBUG
            H5_timer_stop(&timer);
            H5_timer_get_times(timer, &times);
            fstats->stats[1].times.elapsed += times.elapsed;
            fstats->stats[1].times.system += times.system;
            fstats->stats[1].times.user += times.user;

            fstats->stats[1].total += MAX(*nbytes, new_nbytes);
            if (0 == new_nbytes)
                fstats->stats[1].errors += *nbytes;
#endif

            if (0 == new_nbytes) {
                if (cb_struct.func) {
                    H5Z_cb_return_t status;

#ifdef H5_HAVE_THREADS
                    /* If we're using concurrent threads, lock the internal mutex. Assume the user callback is not threadsafe. */
                    if (H5TS_currently_concurrent_g) {
                        if (H5_UNLIKELY(H5TS_internal_lock() < 0))
                            HGOTO_ERROR(H5E_PLINE, H5E_CANTLOCK, FAIL, "can't lock internal mutex");
                        mutex_held = true;
                    }
#endif /* H5_HAVE_THREADS */

                    /* Prepare & restore library for user callback */
                    H5_BEFORE_USER_CB(FAIL)
                        {
                            /* Invoke user callback */
                            status = cb_struct.func(pline->filter[idx].id, *buf, *buf_size, cb_struct.op_data);
                        }
                    H5_AFTER_USER_CB(FAIL)
                    if (H5Z_CB_FAIL == status)
                        HGOTO_ERROR(H5E_PLINE, H5E_READERROR, FAIL, "filter returned failure during read");

#ifdef H5_HAVE_THREADS
                    /* Unlock the internal mutex */
                    if (H5TS_currently_concurrent_g) {
                        assert(mutex_held);
                        if (H5_UNLIKELY(H5TS_internal_unlock() < 0))
                            HGOTO_ERROR(H5E_PLINE, H5E_CANTUNLOCK, FAIL, "can't unlock internal mutex");
                        mutex_held = false;
                    }
                    assert(!mutex_held);
#endif /* H5_HAVE_THREADS */
                }
                else
                    HGOTO_ERROR(H5E_PLINE, H5E_READERROR, FAIL, "filter returned failure during read");

                *nbytes = *buf_size;
                failed |= (unsigned)1 << idx;
            }
            else {
                /* Make sure returned new_nbytes is consistent with the returned buffer size */
                if (H5_UNLIKELY(*buf_size < new_nbytes))
                    HGOTO_ERROR(H5E_PLINE, H5E_BADVALUE, FAIL, "buffer size is too small after filter callback");

                /* Update nbytes */
                *nbytes = new_nbytes;
            }
        }
    }
    else if (pline)
    { /* Write */
        for (idx = 0; idx < pline->nused; idx++) {
            if (*filter_mask & ((unsigned)1 << idx)) {
                failed |= (unsigned)1 << idx;
                continue; /* filter excluded */
            }
            if ((fclass_idx = H5Z__find_idx(pline->filter[idx].id)) < 0) {
                /* Check if filter is optional -- If it isn't, then error */
                if ((pline->filter[idx].flags & H5Z_FLAG_OPTIONAL) == 0)
                    HGOTO_ERROR(H5E_PLINE, H5E_WRITEERROR, FAIL, "required filter is not registered");
                failed |= (unsigned)1 << idx;
                continue; /* filter excluded */
            }             /* end if */

            fclass = &H5Z_table_g[fclass_idx];

            /* Parse the configuration of a filter that reads it at execution time */
            if (H5Z__prepare_config(fclass, &pline->filter[idx]) < 0)
                HGOTO_ERROR(H5E_PLINE, H5E_CANTINIT, FAIL, "can't parse filter configuration string");

#ifdef H5Z_DEBUG
            fstats = &H5Z_stat_table_g[fclass_idx];
            H5_timer_start(&timer);
#endif

#ifdef H5_HAVE_THREADS
            /* We should never enter an internally concurrent section if any filters re-enter HDF5 */
            assert(!H5TS_currently_concurrent_g || (fclass->base.feature_flags & H5Z_FEAT_FILTER_NO_H5_CALLS));

            /* If we're using concurrent threads and the filter is not threadsafe, lock the internal mutex */
            if (H5TS_currently_concurrent_g && !(fclass->base.feature_flags & H5Z_FEAT_FILTER_THREADSAFE)) {
                if (H5_UNLIKELY(H5TS_internal_lock() < 0))
                    HGOTO_ERROR(H5E_PLINE, H5E_CANTLOCK, FAIL, "can't lock internal mutex");
                mutex_held = true;
            }
#endif /* H5_HAVE_THREADS */

            /* Pause errors if the filter is optional or if there's a callback defined */
            if ((pline->filter[idx].flags & H5Z_FLAG_OPTIONAL) || cb_struct.func)
                H5E_PAUSE_ERRORS

            {
                /* Don't prepare for a user callback if this is an internal filter */
                if (fclass->base.id < H5Z_FILTER_RESERVED)
                    new_nbytes = H5Z__call_filter(fclass, flags | (pline->filter[idx].flags),
                                                  &pline->filter[idx], dxpl_id, ndims, scaled, *nbytes,
                                                  buf_size, buf);
                else {
                    /* Prepare & restore library for user callback */
                    H5_BEFORE_USER_CB(FAIL)
                        {
                            new_nbytes = H5Z__call_filter(fclass, flags | (pline->filter[idx].flags),
                                                          &pline->filter[idx], dxpl_id, ndims, scaled,
                                                          *nbytes, buf_size, buf);
                        }
                    H5_AFTER_USER_CB(FAIL)
                }
            }

            if ((pline->filter[idx].flags & H5Z_FLAG_OPTIONAL) || cb_struct.func)
                H5E_RESUME_ERRORS

#ifdef H5_HAVE_THREADS
            /* Unlock the internal mutex */
            if (mutex_held) {
                assert(H5TS_currently_concurrent_g && !(fclass->base.feature_flags & H5Z_FEAT_FILTER_THREADSAFE));
                if (H5_UNLIKELY(H5TS_internal_unlock() < 0))
                    HGOTO_ERROR(H5E_PLINE, H5E_CANTUNLOCK, FAIL, "can't unlock internal mutex");
                mutex_held = false;
            }
            assert(!mutex_held);
#endif /* H5_HAVE_THREADS */

#ifdef H5Z_DEBUG
            H5_timer_stop(&timer);
            H5_timer_get_times(timer, &times);
            fstats->stats[0].times.elapsed += times.elapsed;
            fstats->stats[0].times.system += times.system;
            fstats->stats[0].times.user += times.user;

            fstats->stats[0].total += MAX(*nbytes, new_nbytes);
            if (0 == new_nbytes)
                fstats->stats[0].errors += *nbytes;
#endif

            if (0 == new_nbytes) {
                if (0 == (pline->filter[idx].flags & H5Z_FLAG_OPTIONAL)) {
                    if (cb_struct.func) {
                        H5Z_cb_return_t status;

#ifdef H5_HAVE_THREADS
                        /* If we're using concurrent threads, lock the internal mutex. Assume the user callback is not threadsafe. */
                        if (H5TS_currently_concurrent_g) {
                            if (H5_UNLIKELY(H5TS_internal_lock() < 0))
                                HGOTO_ERROR(H5E_PLINE, H5E_CANTLOCK, FAIL, "can't lock internal mutex");
                            mutex_held = true;
                        }
#endif /* H5_HAVE_THREADS */

                        /* Prepare & restore library for user callback */
                        H5_BEFORE_USER_CB(FAIL)
                            {
                                status = cb_struct.func(pline->filter[idx].id, *buf, *nbytes, cb_struct.op_data);
                            }
                        H5_AFTER_USER_CB(FAIL)
                        if (H5Z_CB_FAIL == status)
                            HGOTO_ERROR(H5E_PLINE, H5E_WRITEERROR, FAIL, "filter returned failure");

#ifdef H5_HAVE_THREADS
                        /* Unlock the internal mutex */
                        if (H5TS_currently_concurrent_g) {
                            assert(mutex_held);
                            if (H5_UNLIKELY(H5TS_internal_unlock() < 0))
                                HGOTO_ERROR(H5E_PLINE, H5E_CANTUNLOCK, FAIL, "can't unlock internal mutex");
                            mutex_held = false;
                        }
                        assert(!mutex_held);
#endif /* H5_HAVE_THREADS */
                    }
                    else
                        HGOTO_ERROR(H5E_PLINE, H5E_WRITEERROR, FAIL, "filter returned failure");

                    *nbytes = *buf_size;
                }
                failed |= (unsigned)1 << idx;
            }
            else {
                /* Make sure returned new_nbytes is consistent with the returned buffer size */
                if (H5_UNLIKELY(*buf_size < new_nbytes))
                    HGOTO_ERROR(H5E_PLINE, H5E_BADVALUE, FAIL, "buffer size is too small after filter callback");

                /* Update nbytes */
                *nbytes = new_nbytes;
            }
        } /* end for */
    }

    *filter_mask = failed;

done:
#ifdef H5_HAVE_THREADS
    /* Unlock the internal mutex */
    if (mutex_held) {
        assert(H5TS_currently_concurrent_g);
        assert(ret_value < 0);
        if (H5TS_internal_unlock() < 0)
            HDONE_ERROR(H5E_PLINE, H5E_CANTUNLOCK, FAIL, "can't unlock internal mutex");
        mutex_held = false;
    }
#endif /* H5_HAVE_THREADS */

    FUNC_LEAVE_NOAPI(ret_value)

    /* clang-format on */
}

/*-------------------------------------------------------------------------
 * Function: H5Z_filter_info
 *
 * Purpose:  Get pointer to filter info for pipeline
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
H5Z_filter_info_t *
H5Z_filter_info(const H5O_pline_t *pline, H5Z_filter_t filter)
{
    size_t             idx;              /* Index of filter in pipeline */
    H5Z_filter_info_t *ret_value = NULL; /* Return value */

    FUNC_ENTER_NOAPI(NULL)

    assert(pline);
    assert(filter >= 0 && filter <= H5Z_FILTER_MAX);

    /* Locate the filter in the pipeline */
    for (idx = 0; idx < pline->nused; idx++)
        if (pline->filter[idx].id == filter)
            break;

    /* Check if the filter was not already in the pipeline */
    if (idx >= pline->nused)
        HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, NULL, "filter not in pipeline");

    /* Set return value */
    ret_value = &pline->filter[idx];

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_filter_info() */

/*-------------------------------------------------------------------------
 * Function: H5Z_filter_in_pline
 *
 * Purpose:  Check whether a filter is in the filter pipeline using the
 *           filter ID.  This function is very similar to H5Z_filter_info
 *
 * Return:   true   - found filter
 *           false  - not found
 *           FAIL   - error
 *-------------------------------------------------------------------------
 */
htri_t
H5Z_filter_in_pline(const H5O_pline_t *pline, H5Z_filter_t filter)
{
    size_t idx;              /* Index of filter in pipeline */
    htri_t ret_value = true; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    assert(pline);
    assert(filter >= 0 && filter <= H5Z_FILTER_MAX);

    /* Locate the filter in the pipeline */
    for (idx = 0; idx < pline->nused; idx++)
        if (pline->filter[idx].id == filter)
            break;

    /* Check if the filter was not already in the pipeline */
    if (idx >= pline->nused)
        ret_value = false;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_filter_in_pline() */

/*-------------------------------------------------------------------------
 * Function: H5Z_all_filters_avail
 *
 * Purpose:  Verify that all the filters in a pipeline are currently
 *           available (i.e. registered)
 *
 * Return:   Non-negative (true/false) on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
htri_t
H5Z_all_filters_avail(const H5O_pline_t *pline)
{
    size_t i, j;             /* Local index variable */
    htri_t ret_value = true; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    /* Check args */
    assert(pline);

    /* Iterate through all the filters in pipeline */
    for (i = 0; i < pline->nused; i++) {
        /* Look for each filter in the list of registered filters */
        for (j = 0; j < H5Z_table_used_g; j++)
            if (H5Z_table_g[j].base.id == pline->filter[i].id)
                break;

        /* Check if we didn't find the filter */
        if (j == H5Z_table_used_g)
            HGOTO_DONE(false);
    } /* end for */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_all_filters_avail() */

/*-------------------------------------------------------------------------
 * Function: H5Z_delete
 *
 * Purpose:  Delete filter FILTER from pipeline PLINE;
 *           deletes all filters if FILTER is H5Z_FILTER_ALL
 *
 * Return:   Non-negative on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_delete(H5O_pline_t *pline, H5Z_filter_t filter)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    /* Check args */
    assert(pline);
    assert(filter >= 0 && filter <= H5Z_FILTER_MAX);

    /* if the pipeline has no filters, just return */
    if (pline->nused == 0)
        HGOTO_DONE(SUCCEED);

    /* Delete all filters */
    if (H5Z_FILTER_ALL == filter) {
        if (H5O_msg_reset(H5O_PLINE_ID, pline) < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTFREE, FAIL, "can't release pipeline info");
    }
    /* Delete filter */
    else {
        size_t idx;           /* Index of filter in pipeline */
        bool   found = false; /* Indicate filter was found in pipeline */

        /* Locate the filter in the pipeline */
        for (idx = 0; idx < pline->nused; idx++)
            if (pline->filter[idx].id == filter) {
                found = true;
                break;
            }

        /* filter was not found in the pipeline */
        if (!found)
            HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "filter not in pipeline");

        /* Free information for deleted filter */
        if (pline->filter[idx].name && pline->filter[idx].name != pline->filter[idx]._name)
            assert((strlen(pline->filter[idx].name) + 1) > H5Z_COMMON_NAME_LEN);
        if (pline->filter[idx].name != pline->filter[idx]._name)
            pline->filter[idx].name = (char *)H5MM_xfree(pline->filter[idx].name);
        if (pline->filter[idx].cd_values && pline->filter[idx].cd_values != pline->filter[idx]._cd_values)
            assert(pline->filter[idx].cd_nelmts > H5Z_COMMON_CD_VALUES);
        if (pline->filter[idx].cd_values != pline->filter[idx]._cd_values)
            pline->filter[idx].cd_values = (unsigned *)H5MM_xfree(pline->filter[idx].cd_values);
        pline->filter[idx].config = (char *)H5MM_xfree(pline->filter[idx].config);
        if (pline->filter[idx].config_parsed) {
            H5Z_config_close(pline->filter[idx].config_parsed);
            pline->filter[idx].config_parsed = NULL;
        }

        /* Remove filter from pipeline array */
        if ((idx + 1) < pline->nused) {
            /* Copy filters down & fix up any client data value arrays using internal storage */
            for (; (idx + 1) < pline->nused; idx++) {
                pline->filter[idx] = pline->filter[idx + 1];
                if (pline->filter[idx].name && (strlen(pline->filter[idx].name) + 1) <= H5Z_COMMON_NAME_LEN)
                    pline->filter[idx].name = pline->filter[idx]._name;
                if (pline->filter[idx].cd_nelmts <= H5Z_COMMON_CD_VALUES)
                    pline->filter[idx].cd_values = pline->filter[idx]._cd_values;
            }
        }

        /* Decrement number of used filters */
        pline->nused--;

        /* Reset information for previous last filter in pipeline */
        memset(&pline->filter[pline->nused], 0, sizeof(H5Z_filter_info_t));
    } /* end else */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_delete() */

/*-------------------------------------------------------------------------
 * Function: H5Zget_filter_info
 *
 * Purpose:  Gets information about a pipeline data filter and stores it
 *           in filter_config_flags.
 *
 * Return:   zero on success
 *           negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Zget_filter_info(H5Z_filter_t filter, unsigned *filter_config_flags /*out*/)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_API(FAIL)

    /* Get the filter info */
    if (H5Z_get_filter_info(filter, filter_config_flags) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "Filter info not retrieved");

done:
    FUNC_LEAVE_API(ret_value)
} /* end H5Zget_filter_info() */

/*-------------------------------------------------------------------------
 * Function: H5Zget_filter_class_info
 *
 * Purpose:  Retrieves registry-level information about a filter.
 *
 * Return:   Non-negative on success / Negative on failure
 *
 * Since:    3.0.0
 *-------------------------------------------------------------------------
 */
herr_t
H5Zget_filter_class_info(H5Z_filter_t filter, H5Z_class_info_t *info /*out*/)
{
    H5Z_entry_t *entry = NULL;
    htri_t       avail;
    herr_t       ret_value = SUCCEED;

    FUNC_ENTER_API(FAIL)

    if (info == NULL)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "info pointer must not be NULL");
    if (info->version != H5Z_CLASS_INFO_VERSION)
        HGOTO_ERROR(H5E_ARGS, H5E_VERSION, FAIL, "unsupported H5Z_class_info_t version %u (expected %u)",
                    info->version, H5Z_CLASS_INFO_VERSION);
    if (filter < 0 || filter > H5Z_FILTER_MAX)
        HGOTO_ERROR(H5E_ARGS, H5E_BADVALUE, FAIL, "invalid filter identification number");

    memset(info, 0, sizeof(*info));
    info->version = H5Z_CLASS_INFO_VERSION;
    info->id      = filter;

    /* Loads the plugin if needed */
    if ((avail = H5Z_filter_avail(filter)) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_CANTGET, FAIL, "can't check filter availability");
    if (!avail)
        HGOTO_ERROR(H5E_PLINE, H5E_NOFILTER, FAIL, "filter not registered");

    if (H5Z_find_entry(false, filter, &entry) < 0 || entry == NULL)
        HGOTO_ERROR(H5E_PLINE, H5E_NOTFOUND, FAIL, "filter entry not found after availability check");

    if (entry->base.encoder_present)
        info->config_flags |= H5Z_FILTER_CONFIG_ENCODE_ENABLED;
    if (entry->base.decoder_present)
        info->config_flags |= H5Z_FILTER_CONFIG_DECODE_ENABLED;

    info->name          = entry->base.name;
    info->description   = entry->description;
    info->feature_flags = entry->base.feature_flags;

done:
    FUNC_LEAVE_API(ret_value)
} /* end H5Zget_filter_class_info() */

/*-------------------------------------------------------------------------
 * Function: H5Z_get_filter_info
 *
 * Purpose:  Gets information about a pipeline data filter and stores it
 *           in filter_config_flags.
 *
 * Return:   zero on success
 *           negative on failure
 *-------------------------------------------------------------------------
 */
herr_t
H5Z_get_filter_info(H5Z_filter_t filter, unsigned int *filter_config_flags)
{
    H5Z_entry_t *fentry    = NULL;
    herr_t       ret_value = SUCCEED;

    FUNC_ENTER_NOAPI(FAIL)

    /* Look up the filter class info */
    if (H5Z_find_entry(false, filter, &fentry) < 0)
        HGOTO_ERROR(H5E_PLINE, H5E_BADVALUE, FAIL, "Filter not defined");

    /* Set the filter config flags for the application */
    if (filter_config_flags != NULL) {
        *filter_config_flags = 0;

        if (fentry->base.encoder_present)
            *filter_config_flags |= H5Z_FILTER_CONFIG_ENCODE_ENABLED;
        if (fentry->base.decoder_present)
            *filter_config_flags |= H5Z_FILTER_CONFIG_DECODE_ENABLED;
    } /* end if */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_get_filter_info() */

#ifdef H5_HAVE_THREADS
/*-------------------------------------------------------------------------
 * Function: H5Z_no_filters_reenter_h5
 *
 * Purpose:  Returns true if every filter in the pipeline has the
 *           H5Z_FEAT_FILTER_NO_H5_CALLS feature flag set.
 *
 * Return:   Non-negative (true/false) on success
 *           Negative on failure
 *-------------------------------------------------------------------------
 */
htri_t
H5Z_no_filters_reenter_h5(const H5O_pline_t *pline)
{
    size_t i;                /* Local index variable */
    int    fclass_idx;       /* Index of filter class in global table */
    htri_t ret_value = true; /* Return value */

    FUNC_ENTER_NOAPI(FAIL)

    /* Check args */
    assert(pline);

    /* Iterate through all the filters in pipeline */
    for (i = 0; i < pline->nused; i++) {
        /* Load the filter. If not found return false. We do this to avoid violating the assumption in
         * H5Z__find_idx_load() that, when called via H5Z_pipeline() in internally concurrent code, everything
         * has been loaded previously via H5Z_no_filters_reenter_h5(). We could relax this requirement but
         * would have to protect some code in H5Z__find_idx_load() behind a mutex. */
        if ((fclass_idx = H5Z__find_idx_load(&(pline->filter[i]), false)) == H5Z_FIND_NOT_FOUND)
            HGOTO_DONE(false);
        else if (fclass_idx < 0)
            HGOTO_ERROR(H5E_PLINE, H5E_CANTLOAD, FAIL, "can't load filter");

        /* Check if the filter reenters HDF5, if so, short circuit return false */
        if (!(H5Z_table_g[fclass_idx].base.feature_flags & H5Z_FEAT_FILTER_NO_H5_CALLS))
            HGOTO_DONE(false);
    }

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5Z_no_filters_reenter_h5() */
#endif /* H5_HAVE_THREADS */

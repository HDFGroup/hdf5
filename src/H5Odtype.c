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

#include "H5Omodule.h" /* This source code file is part of the H5O module */
#define H5T_FRIEND     /*prevent warning from including H5Tpkg   */

#include "H5private.h"   /* Generic Functions    */
#include "H5Dprivate.h"  /* Datasets	            */
#include "H5Eprivate.h"  /* Error handling       */
#include "H5Fprivate.h"  /* Files                */
#include "H5FLprivate.h" /* Free Lists           */
#include "H5MMprivate.h" /* Memory management    */
#include "H5Opkg.h"      /* Object headers       */
#include "H5Tpkg.h"      /* Datatypes            */
#include "H5VMprivate.h" /* Vectors and arrays   */

/* PRIVATE PROTOTYPES */
static herr_t H5O__dtype_encode(H5F_t *f, uint8_t *p, const void *mesg);
static void  *H5O__dtype_decode(H5F_t *f, H5O_t *open_oh, unsigned mesg_flags, unsigned *ioflags,
                                size_t p_size, const uint8_t *p);
static void  *H5O__dtype_copy(const void *_mesg, void *_dest);
static size_t H5O__dtype_size(const H5F_t *f, const void *_mesg);
static herr_t H5O__dtype_reset(void *_mesg);
static herr_t H5O__dtype_free(void *_mesg);
static herr_t H5O__dtype_set_share(void *_mesg, const H5O_shared_t *sh);
static htri_t H5O__dtype_can_share(const void *_mesg);
static herr_t H5O__dtype_pre_copy_file(H5F_t *file_src, const void *mesg_src, bool *deleted,
                                       const H5O_copy_t *cpy_info, void *_udata);
static void  *H5O__dtype_copy_file(H5F_t *file_src, const H5O_msg_class_t *mesg_type, void *native_src,
                                   H5F_t *file_dst, bool *recompute_size, H5O_copy_t *cpy_info, void *udata);
static herr_t H5O__dtype_shared_post_copy_upd(const H5O_loc_t *src_oloc, const void *mesg_src,
                                              H5O_loc_t *dst_oloc, void *mesg_dst, H5O_copy_t *cpy_info);
static herr_t H5O__dtype_debug(H5F_t *f, const void *_mesg, FILE *stream, int indent, int fwidth);

/* Set up & include shared message "interface" info */
#define H5O_SHARED_TYPE        H5O_MSG_DTYPE
#define H5O_SHARED_DECODE      H5O__dtype_shared_decode
#define H5O_SHARED_DECODE_REAL H5O__dtype_decode
#define H5O_SHARED_ENCODE      H5O__dtype_shared_encode
#define H5O_SHARED_ENCODE_REAL H5O__dtype_encode
#define H5O_SHARED_SIZE        H5O__dtype_shared_size
#define H5O_SHARED_SIZE_REAL   H5O__dtype_size
#define H5O_SHARED_DELETE      H5O__dtype_shared_delete
#undef H5O_SHARED_DELETE_REAL
#define H5O_SHARED_LINK H5O__dtype_shared_link
#undef H5O_SHARED_LINK_REAL
#define H5O_SHARED_COPY_FILE      H5O__dtype_shared_copy_file
#define H5O_SHARED_COPY_FILE_REAL H5O__dtype_copy_file
#define H5O_SHARED_POST_COPY_FILE H5O__dtype_shared_post_copy_file
#undef H5O_SHARED_POST_COPY_FILE_REAL
#define H5O_SHARED_POST_COPY_FILE_UPD H5O__dtype_shared_post_copy_upd
#define H5O_SHARED_DEBUG              H5O__dtype_shared_debug
#define H5O_SHARED_DEBUG_REAL         H5O__dtype_debug
#include "H5Oshared.h" /* Shared Object Header Message Callbacks */

/* Macros to check for the proper version of a datatype */
#ifdef H5_STRICT_FORMAT_CHECKS
/* If the version is too low, give an error.  No error if nochange is set
 * because in that case we are either debugging or deleting the object header */
#define H5O_DTYPE_CHECK_VERSION(DT, VERS, MIN_VERS, IOF, CLASS, ERR)                                         \
    if (((VERS) < (MIN_VERS)) && !(*(IOF) & H5O_DECODEIO_NOCHANGE))                                          \
        HGOTO_ERROR(H5E_DATATYPE, H5E_VERSION, ERR, "incorrect " CLASS " datatype version");
#else /* H5_STRICT_FORMAT_CHECKS */
/* If the version is too low and we are allowed to change the message, upgrade
 * it and mark the object header as dirty */
#define H5O_DTYPE_CHECK_VERSION(DT, VERS, MIN_VERS, IOF, CLASS, ERR)                                         \
    if (((VERS) < (MIN_VERS)) && !(*(IOF) & H5O_DECODEIO_NOCHANGE)) {                                        \
        (VERS) = (MIN_VERS);                                                                                 \
        if (H5T__upgrade_version((DT), (VERS)) < 0)                                                          \
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTSET, FAIL, "can't upgrade " CLASS " encoding version");        \
        *(IOF) |= H5O_DECODEIO_DIRTY;                                                                        \
    }  /* end if */
#endif /* H5_STRICT_FORMAT_CHECKS */

/* This message derives from H5O message class */
const H5O_msg_class_t H5O_MSG_DTYPE[1] = {{
    H5O_DTYPE_ID,                              /* message id number		*/
    "datatype",                                /* message name for debugging	*/
    sizeof(H5T_t),                             /* native message size		*/
    H5O_SHARE_IS_SHARABLE | H5O_SHARE_IN_OHDR, /* messages are shareable?       */
    H5O__dtype_shared_decode,                  /* decode message		*/
    H5O__dtype_shared_encode,                  /* encode message		*/
    H5O__dtype_copy,                           /* copy the native value	*/
    H5O__dtype_shared_size,                    /* size of raw message		*/
    H5O__dtype_reset,                          /* reset method			*/
    H5O__dtype_free,                           /* free method			*/
    H5O__dtype_shared_delete,                  /* file delete method		*/
    H5O__dtype_shared_link,                    /* link method			*/
    H5O__dtype_set_share,                      /* set share method		*/
    H5O__dtype_can_share,                      /* can share method		*/
    H5O__dtype_pre_copy_file,                  /* pre copy native value to file */
    H5O__dtype_shared_copy_file,               /* copy native value to file    */
    H5O__dtype_shared_post_copy_file,          /* post copy native value to file */
    NULL,                                      /* get creation index		*/
    NULL,                                      /* set creation index		*/
    H5O__dtype_shared_debug                    /* debug the message		*/
}};

/* Maximum number of dimensions of a version 1 compound array member */
#define H5O_DTYPE_COMPND_V1_MAX_NDIMS 4

/* Number of decode frames kept on the C stack before spilling to the heap */
#define H5O_DTYPE_DECODE_INLINE_FRAMES 16

/* Decode state of one datatype that is still waiting for a child datatype.
 * The datatype message is untrusted input, so nesting is tracked on an
 * explicit stack instead of the C stack.
 */
typedef struct H5O_dtype_decode_frame_t {
    H5T_t   *dt;                                 /* Datatype being decoded */
    H5T_t   *temp_type;                          /* Compound member type not yet owned by dt */
    char    *memb_name;                          /* Member name not yet owned by dt */
    hsize_t  dim[H5O_DTYPE_COMPND_V1_MAX_NDIMS]; /* Dimensions of a v1 array member */
    size_t   memb_offset;                        /* Offset of the current compound member */
    size_t   max_memb_pos;                       /* Maximum member covered, so far */
    unsigned version;                            /* Version of dt */
    unsigned nmembs;                             /* Number of members (compound, enum) */
    unsigned offset_nbytes;                      /* Size needed to encode member offsets */
    unsigned max_version;                        /* Maximum member version */
    unsigned upgrade_to;                         /* Version number we can "soft" upgrade to */
    unsigned upgraded_to;                        /* Version dt's whole subtree is known to be at */
    unsigned ndims;                              /* Number of dimensions of a v1 array member */
    bool     can_upgrade;                        /* Whether the parent's version can be upgraded */
    uint8_t  phase;                              /* 0 = decode header, 1 = resume after child */
} H5O_dtype_decode_frame_t;

/* Check that a datatype's version is not lower than the version of its single
 * parent (or a fixed minimum).  Unlike H5O_DTYPE_CHECK_VERSION, avoid walking
 * the entire subtree again when the child already upgraded it to a high enough
 * version, so that deep chains of single-parent types cost O(depth), not
 * O(depth^2).
 */
#ifdef H5_STRICT_FORMAT_CHECKS
#define H5O_DTYPE_CHECK_VERSION_PARENT(FRAME, DT, MIN_VERS, IOF, CHILD_UPG, CLASS)                           \
    if (((FRAME)->version < (MIN_VERS)) && !(*(IOF) & H5O_DECODEIO_NOCHANGE))                                \
        HGOTO_ERROR(H5E_DATATYPE, H5E_VERSION, FAIL, "incorrect " CLASS " datatype version");
#else /* H5_STRICT_FORMAT_CHECKS */
#define H5O_DTYPE_CHECK_VERSION_PARENT(FRAME, DT, MIN_VERS, IOF, CHILD_UPG, CLASS)                           \
    if (((FRAME)->version < (MIN_VERS)) && !(*(IOF) & H5O_DECODEIO_NOCHANGE)) {                              \
        (FRAME)->version = (MIN_VERS);                                                                       \
        *(IOF) |= H5O_DECODEIO_DIRTY;                                                                        \
        if ((CHILD_UPG) >= (FRAME)->version) {                                                               \
            /* The subtree below DT is already at this version: only DT is left to upgrade */                \
            if ((DT)->shared->type == H5T_ARRAY || (DT)->shared->type == H5T_ENUM) {                         \
                if ((FRAME)->version > (DT)->shared->version)                                                \
                    (DT)->shared->version = (FRAME)->version;                                                \
            }                                                                                                \
            else if ((DT)->shared->parent->shared->version > (DT)->shared->version)                          \
                (DT)->shared->version = (DT)->shared->parent->shared->version;                               \
            (FRAME)->upgraded_to = (CHILD_UPG);                                                              \
        }                                                                                                    \
        else {                                                                                               \
            if (H5T__upgrade_version((DT), (FRAME)->version) < 0)                                            \
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTSET, FAIL, "can't upgrade " CLASS " encoding version");    \
            (FRAME)->upgraded_to = (FRAME)->version;                                                         \
        }                                                                                                    \
    }
#endif /* H5_STRICT_FORMAT_CHECKS */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_decode_push
 *
 * Purpose:     Pushes a new frame for datatype CHILD on the decode stack,
 *              moving the stack from the C stack to the heap when needed.
 *              The caller must not hold pointers into the stack across this
 *              call.
 *
 * Return:      Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_decode_push(H5O_dtype_decode_frame_t **stack, H5O_dtype_decode_frame_t *inline_stack,
                       size_t *depth, size_t *alloc, H5T_t *child)
{
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    if (*depth == *alloc) {
        H5O_dtype_decode_frame_t *new_stack;

        if (*alloc > SIZE_MAX / 2 / sizeof(H5O_dtype_decode_frame_t))
            HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, FAIL, "datatype decode stack too large");

        if (*stack == inline_stack) {
            if (NULL == (new_stack = (H5O_dtype_decode_frame_t *)H5MM_malloc(
                             2 * *alloc * sizeof(H5O_dtype_decode_frame_t))))
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");
            H5MM_memcpy(new_stack, inline_stack, *depth * sizeof(H5O_dtype_decode_frame_t));
        }
        else if (NULL == (new_stack = (H5O_dtype_decode_frame_t *)H5MM_realloc(
                              *stack, 2 * *alloc * sizeof(H5O_dtype_decode_frame_t))))
            HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");

        *stack = new_stack;
        *alloc *= 2;
    }

    memset(&(*stack)[*depth], 0, sizeof(H5O_dtype_decode_frame_t));
    (*stack)[*depth].dt = child;
    (*depth)++;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode_push() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_decode_compnd_member
 *
 * Purpose:     Decodes the name, offset and (version 1) array information
 *              of the next compound member of FRAME's datatype, and
 *              allocates the member's datatype in frame->temp_type, ready
 *              to be decoded.
 *
 * Return:      Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_decode_compnd_member(const uint8_t **pp, H5O_dtype_decode_frame_t *frame, bool skip,
                                const uint8_t *p_end)
{
    H5T_t   *dt                 = frame->dt;
    size_t   actual_name_length = 0; /* Actual length of name */
    unsigned memb_idx;               /* Local index counter */
    herr_t   ret_value          = SUCCEED;

    FUNC_ENTER_PACKAGE

    frame->ndims = 0;

    /* Get the length of the field name */
    if (!skip) {
        /* There is a realistic buffer end, so check bounds */

        size_t max = (size_t)(p_end - *pp + 1); /* Max possible name length */

        actual_name_length = strnlen((const char *)*pp, max);
        if (actual_name_length == max)
            HGOTO_ERROR(H5E_OHDR, H5E_NOSPACE, FAIL, "field name not null terminated");
    }
    else {
        /* The buffer end can't be determined when it's an unbounded buffer
         * passed via H5Tdecode(), so don't bounds check and hope for
         * the best.
         */
        actual_name_length = strlen((const char *)*pp);
    }

    if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, actual_name_length, p_end))
        HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");

    /* Check for duplicated field name */
    for (memb_idx = 0; memb_idx < dt->shared->u.compnd.nmembs; memb_idx++)
        if (0 == strcmp((const char *)*pp, dt->shared->u.compnd.memb[memb_idx].name))
            HGOTO_ERROR(H5E_OHDR, H5E_BADVALUE, FAIL,
                        "duplicated compound field name '%s', for fields %u and %u", (const char *)*pp,
                        memb_idx, dt->shared->u.compnd.nmembs);

    /* Decode the field name */
    if (NULL == (frame->memb_name = H5MM_xstrdup((const char *)*pp)))
        HGOTO_ERROR(H5E_RESOURCE, H5E_CANTCOPY, FAIL, "can't duplicate compound member name string");

    /* Version 3 of the datatype message eliminated the padding to multiple of 8 bytes */
    if (frame->version >= H5O_DTYPE_VERSION_3) {
        /* Advance past name, including null terminator */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, actual_name_length + 1, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        *pp += actual_name_length + 1;
    }
    else {
        /* Advance multiple of 8 w/ null terminator */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, ((actual_name_length + 8) / 8) * 8, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        *pp += ((actual_name_length + 8) / 8) * 8;
    }

    /* Decode the field offset */
    /* (starting with version 3 of the datatype message, use the minimum # of bytes required) */
    if (frame->version >= H5O_DTYPE_VERSION_3) {
        H5_WARN_USELESS_COMPARISON_OFF
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, frame->offset_nbytes, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        H5_WARN_USELESS_COMPARISON_ON
        UINT32DECODE_VAR(*pp, dt->shared->u.compnd.memb[dt->shared->u.compnd.nmembs].offset,
                         frame->offset_nbytes);
    }
    else {
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        UINT32DECODE(*pp, dt->shared->u.compnd.memb[dt->shared->u.compnd.nmembs].offset);
    }

    /* Older versions of the library allowed a field to have
     * intrinsic 'arrayness'.  Newer versions of the library
     * use the separate array datatypes. */
    if (frame->version == H5O_DTYPE_VERSION_1) {
        /* Decode the number of dimensions */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 1, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        frame->ndims = *(*pp)++;

        /* Check that ndims is valid */
        if (frame->ndims > H5O_DTYPE_COMPND_V1_MAX_NDIMS)
            HGOTO_ERROR(H5E_DATATYPE, H5E_BADTYPE, FAIL, "invalid number of dimensions for array");

        /* Skip reserved bytes */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 3, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        *pp += 3;

        /* Skip dimension permutation */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        *pp += 4;

        /* Skip reserved bytes */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        *pp += 4;

        /* Decode array dimension sizes */
        if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, (H5O_DTYPE_COMPND_V1_MAX_NDIMS * 4), p_end))
            HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
        for (int i = 0; i < H5O_DTYPE_COMPND_V1_MAX_NDIMS; i++)
            UINT32DECODE(*pp, frame->dim[i]);
    }

    /* Allocate space for the field's datatype */
    if (NULL == (frame->temp_type = H5T__alloc()))
        HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode_compnd_member() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_decode_start
 *
 * Purpose:     Decodes the header of the datatype of FRAME.  If the
 *              datatype has a child datatype that must be decoded first,
 *              returns it in *child (and sets frame->phase to 1);
 *              otherwise *child is NULL and the datatype is complete.
 *
 * Return:      Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_decode_start(const uint8_t **pp, H5O_dtype_decode_frame_t *frame, bool skip, const uint8_t *p_end,
                        H5T_t **child /*out*/)
{
    H5T_t   *dt        = frame->dt;
    unsigned flags;
    unsigned version;
    herr_t   ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    assert(pp && *pp);
    assert(dt && dt->shared);

    *child = NULL;

    /* Version, class & flags */
    if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
        HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
    UINT32DECODE(*pp, flags);
    version = (flags >> 4) & 0x0f;
    if (version < H5O_DTYPE_VERSION_1 || version > H5O_DTYPE_VERSION_LATEST)
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTLOAD, FAIL, "bad version number for datatype message");
    dt->shared->version = version;
    frame->version      = version;
    dt->shared->type    = (H5T_class_t)(flags & 0x0f);
    flags >>= 8;

    /* Size */
    if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
        HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
    UINT32DECODE(*pp, dt->shared->size);

    /* Check for invalid datatype size */
    if (dt->shared->size == 0)
        HGOTO_ERROR(H5E_OHDR, H5E_BADVALUE, FAIL, "invalid datatype size");

    switch (dt->shared->type) {
        case H5T_INTEGER:
            /*
             * Integer types...
             */
            dt->shared->u.atomic.order    = (flags & 0x1) ? H5T_ORDER_BE : H5T_ORDER_LE;
            dt->shared->u.atomic.lsb_pad  = (flags & 0x2) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            dt->shared->u.atomic.msb_pad  = (flags & 0x4) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            dt->shared->u.atomic.u.i.sign = (flags & 0x8) ? H5T_SGN_2 : H5T_SGN_NONE;
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 2 + 2, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            UINT16DECODE(*pp, dt->shared->u.atomic.offset);
            UINT16DECODE(*pp, dt->shared->u.atomic.prec);

            /* Sanity checks */
            if (dt->shared->u.atomic.offset >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "integer offset out of bounds");
            if (0 == dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "precision is zero");
            if (((dt->shared->u.atomic.offset + dt->shared->u.atomic.prec) - 1) >=
                ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "integer offset+precision out of bounds");
            break;

        case H5T_FLOAT:
            /*
             * Floating-point types...
             */
            dt->shared->u.atomic.order = (flags & 0x1) ? H5T_ORDER_BE : H5T_ORDER_LE;
            if (version >= H5O_DTYPE_VERSION_3) {
                /* Unsupported byte order*/
                if ((flags & 0x40) && !(flags & 0x1))
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL, "bad byte order for datatype message");

                /* VAX order if both 1st and 6th bits are turned on*/
                if (flags & 0x40) {
                    if ((dt->shared->size % 2) != 0)
                        HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL,
                                    "VAX byte order requires an even datatype size");
                    dt->shared->u.atomic.order = H5T_ORDER_VAX;
                }
            }
            dt->shared->u.atomic.lsb_pad = (flags & 0x2) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            dt->shared->u.atomic.msb_pad = (flags & 0x4) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            dt->shared->u.atomic.u.f.pad = (flags & 0x8) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            switch ((flags >> 4) & 0x03) {
                case 0:
                    dt->shared->u.atomic.u.f.norm = H5T_NORM_NONE;
                    break;

                case 1:
                    dt->shared->u.atomic.u.f.norm = H5T_NORM_MSBSET;
                    break;

                case 2:
                    dt->shared->u.atomic.u.f.norm = H5T_NORM_IMPLIED;
                    break;

                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL, "unknown floating-point normalization");
            }
            dt->shared->u.atomic.u.f.sign = (flags >> 8) & 0xff;
            if (dt->shared->u.atomic.u.f.sign >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "sign bit position out of bounds");

            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 2 + 2, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            UINT16DECODE(*pp, dt->shared->u.atomic.offset);
            UINT16DECODE(*pp, dt->shared->u.atomic.prec);

            /* Sanity checks */
            if ((uint64_t)dt->shared->u.atomic.offset >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "floating-point offset out of bounds");
            if (0 == dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "floating-point precision is zero");
            if (((uint64_t)dt->shared->u.atomic.offset + dt->shared->u.atomic.prec) >
                ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL,
                            "floating-point offset+precision out of bounds");

            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 1 + 1, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            dt->shared->u.atomic.u.f.epos  = *(*pp)++;
            dt->shared->u.atomic.u.f.esize = *(*pp)++;
            if (dt->shared->u.atomic.u.f.esize == 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "exponent size can't be zero");
            if (dt->shared->u.atomic.u.f.epos >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "exponent starting position out of bounds");
            if (((dt->shared->u.atomic.u.f.epos + dt->shared->u.atomic.u.f.esize) - 1) >=
                ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "exponent range out of bounds");

            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 1 + 1, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            dt->shared->u.atomic.u.f.mpos  = *(*pp)++;
            dt->shared->u.atomic.u.f.msize = *(*pp)++;
            if (dt->shared->u.atomic.u.f.msize == 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "mantissa size can't be zero");
            if (dt->shared->u.atomic.u.f.mpos >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "mantissa starting position out of bounds");
            if (((dt->shared->u.atomic.u.f.mpos + dt->shared->u.atomic.u.f.msize) - 1) >=
                ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "mantissa range out of bounds");

            /* All fields must lie within the significant bits [offset, offset + prec) */
            if (dt->shared->u.atomic.u.f.sign < dt->shared->u.atomic.offset ||
                (uint64_t)dt->shared->u.atomic.u.f.sign >=
                    (uint64_t)dt->shared->u.atomic.offset + dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "sign bit outside the significant bits");
            if (dt->shared->u.atomic.u.f.epos < dt->shared->u.atomic.offset ||
                (uint64_t)dt->shared->u.atomic.u.f.epos + dt->shared->u.atomic.u.f.esize >
                    (uint64_t)dt->shared->u.atomic.offset + dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "exponent field outside the significant bits");
            if (dt->shared->u.atomic.u.f.mpos < dt->shared->u.atomic.offset ||
                (uint64_t)dt->shared->u.atomic.u.f.mpos + dt->shared->u.atomic.u.f.msize >
                    (uint64_t)dt->shared->u.atomic.offset + dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "mantissa field outside the significant bits");

            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 4, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            UINT32DECODE(*pp, dt->shared->u.atomic.u.f.ebias);

            /* Sanity check bits don't overlap */
            if (H5_RANGE_OVERLAP(dt->shared->u.atomic.u.f.sign, dt->shared->u.atomic.u.f.sign,
                                 dt->shared->u.atomic.u.f.epos,
                                 ((dt->shared->u.atomic.u.f.epos + dt->shared->u.atomic.u.f.esize) - 1)))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "exponent and sign positions overlap");
            if (H5_RANGE_OVERLAP(dt->shared->u.atomic.u.f.sign, dt->shared->u.atomic.u.f.sign,
                                 dt->shared->u.atomic.u.f.mpos,
                                 ((dt->shared->u.atomic.u.f.mpos + dt->shared->u.atomic.u.f.msize) - 1)))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "mantissa and sign positions overlap");
            if (H5_RANGE_OVERLAP(dt->shared->u.atomic.u.f.epos,
                                 ((dt->shared->u.atomic.u.f.epos + dt->shared->u.atomic.u.f.esize) - 1),
                                 dt->shared->u.atomic.u.f.mpos,
                                 ((dt->shared->u.atomic.u.f.mpos + dt->shared->u.atomic.u.f.msize) - 1)))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "mantissa and exponent positions overlap");
            break;

        case H5T_TIME:
            /*
             * Time datatypes...
             */
            dt->shared->u.atomic.order = (flags & 0x1) ? H5T_ORDER_BE : H5T_ORDER_LE;
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 2, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            UINT16DECODE(*pp, dt->shared->u.atomic.prec);
            break;

        case H5T_STRING:
            /*
             * Character string types...
             */
            dt->shared->u.atomic.order   = H5T_ORDER_NONE;
            dt->shared->u.atomic.prec    = 8 * dt->shared->size;
            dt->shared->u.atomic.offset  = 0;
            dt->shared->u.atomic.lsb_pad = H5T_PAD_ZERO;
            dt->shared->u.atomic.msb_pad = H5T_PAD_ZERO;

            dt->shared->u.atomic.u.s.pad  = (H5T_str_t)(flags & 0x0f);
            dt->shared->u.atomic.u.s.cset = (H5T_cset_t)((flags >> 4) & 0x0f);
            break;

        case H5T_BITFIELD:
            /*
             * Bit fields...
             */
            dt->shared->u.atomic.order   = (flags & 0x1) ? H5T_ORDER_BE : H5T_ORDER_LE;
            dt->shared->u.atomic.lsb_pad = (flags & 0x2) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            dt->shared->u.atomic.msb_pad = (flags & 0x4) ? H5T_PAD_ONE : H5T_PAD_ZERO;
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 2 + 2, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            UINT16DECODE(*pp, dt->shared->u.atomic.offset);
            UINT16DECODE(*pp, dt->shared->u.atomic.prec);

            /* Sanity checks */
            if (dt->shared->u.atomic.offset >= ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "bitfield offset out of bounds");
            if (0 == dt->shared->u.atomic.prec)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "bitfield precision is zero");
            if (((dt->shared->u.atomic.offset + dt->shared->u.atomic.prec) - 1) >=
                ((uint64_t)dt->shared->size * 8))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADRANGE, FAIL, "bitfield offset+precision out of bounds");

            break;

        case H5T_OPAQUE: {
            size_t z;

            /*
             * Opaque types...
             */

            /* The opaque tag flag field must be aligned */
            z = flags & (H5T_OPAQUE_TAG_MAX - 1);
            if (0 != (z & 0x7))
                HGOTO_ERROR(H5E_OHDR, H5E_BADVALUE, FAIL, "opaque flag field must be aligned");

            if (NULL == (dt->shared->u.opaque.tag = (char *)H5MM_malloc(z + 1)))
                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");

            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, z, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            H5MM_memcpy(dt->shared->u.opaque.tag, *pp, z);
            dt->shared->u.opaque.tag[z] = '\0';

            *pp += z;
            break;
        }

        case H5T_COMPOUND: {
            /* Compute the # of bytes required to store a member offset */
            frame->offset_nbytes = H5VM_limit_enc_size((uint64_t)dt->shared->size);

            /*
             * Compound datatypes...
             */
            frame->nmembs = flags & 0xffff;
            if (frame->nmembs == 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "invalid number of members: %u",
                            frame->nmembs);
            if (NULL == (dt->shared->u.compnd.memb =
                             (H5T_cmemb_t *)H5MM_calloc((size_t)frame->nmembs * sizeof(H5T_cmemb_t))))
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTALLOC, FAIL, "memory allocation failed");
            dt->shared->u.compnd.nalloc = frame->nmembs;

            if (dt->shared->u.compnd.memb_size != 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "member size not initialized to zero");

            dt->shared->u.compnd.nmembs = 0;
            if (H5O__dtype_decode_compnd_member(pp, frame, skip, p_end) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "unable to decode compound member");
            *child = frame->temp_type;
        } break;

        case H5T_REFERENCE:
            /*
             * Reference datatypes...
             */
            dt->shared->u.atomic.order   = H5T_ORDER_NONE;
            dt->shared->u.atomic.prec    = 8 * dt->shared->size;
            dt->shared->u.atomic.offset  = 0;
            dt->shared->u.atomic.lsb_pad = H5T_PAD_ZERO;
            dt->shared->u.atomic.msb_pad = H5T_PAD_ZERO;

            /* Set reference type */
            dt->shared->u.atomic.u.r.rtype = (H5R_type_t)(flags & 0x0f);
            if (dt->shared->u.atomic.u.r.rtype <= H5R_BADTYPE ||
                dt->shared->u.atomic.u.r.rtype >= H5R_MAXTYPE)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "invalid reference type");

            /* Set generic flag */
            if (dt->shared->u.atomic.u.r.rtype == H5R_OBJECT2 ||
                dt->shared->u.atomic.u.r.rtype == H5R_DATASET_REGION2 ||
                dt->shared->u.atomic.u.r.rtype == H5R_ATTR) {
                dt->shared->u.atomic.u.r.opaque  = true;
                dt->shared->u.atomic.u.r.version = (unsigned)((flags >> 4) & 0x0f);
                if (dt->shared->u.atomic.u.r.version != H5R_ENCODE_VERSION)
                    HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "reference version does not match");
            }
            else
                dt->shared->u.atomic.u.r.opaque = false;

            /* This type needs conversion */
            dt->shared->force_conv = true;

            /* Mark location of this type as undefined for now.  The caller
             * function should decide the location. */
            if (H5T__ref_set_loc(dt, NULL, H5T_LOC_BADLOC) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "invalid datatype location");
            break;

        case H5T_ENUM:
            /*
             * Enumeration datatypes...
             */
            frame->nmembs = flags & 0xffff;
            if (NULL == (dt->shared->parent = H5T__alloc()))
                HGOTO_ERROR(H5E_RESOURCE, H5E_CANTALLOC, FAIL, "can't allocate parent datatype");
            *child = dt->shared->parent;
            break;

        case H5T_VLEN:
            /*
             * Variable length datatypes...
             */
            /* Set the type of VL information, either sequence or string */
            dt->shared->u.vlen.type = (H5T_vlen_type_t)(flags & 0x0f);
            if (dt->shared->u.vlen.type != H5T_VLEN_SEQUENCE && dt->shared->u.vlen.type != H5T_VLEN_STRING)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "invalid VL datatype type");
            if (dt->shared->u.vlen.type == H5T_VLEN_STRING) {
                dt->shared->u.vlen.pad  = (H5T_str_t)((flags >> 4) & 0x0f);
                dt->shared->u.vlen.cset = (H5T_cset_t)((flags >> 8) & 0x0f);
            }

            /* Decode base type of VL information */
            if (NULL == (dt->shared->parent = H5T__alloc()))
                HGOTO_ERROR(H5E_DATATYPE, H5E_NOSPACE, FAIL, "memory allocation failed");
            *child = dt->shared->parent;
            break;

        case H5T_ARRAY:
            /*
             * Array datatypes...
             */
            /* Decode the number of dimensions */
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 1, p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            dt->shared->u.array.ndims = *(*pp)++;

            /* Double-check the number of dimensions */
            if (dt->shared->u.array.ndims > H5S_MAX_RANK)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTLOAD, FAIL, "too many dimensions for array datatype");

            /* Skip reserved bytes, if version has them */
            if (version < H5O_DTYPE_VERSION_3) {
                if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, 3, p_end))
                    HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
                *pp += 3;
            }

            /* Decode array dimension sizes & compute number of elements */
            dt->shared->u.array.nelem = 1;
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, (dt->shared->u.array.ndims * 4), p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            for (unsigned u = 0; u < dt->shared->u.array.ndims; u++) {
                UINT32DECODE(*pp, dt->shared->u.array.dim[u]);
                if (dt->shared->u.array.dim[u] != 0 &&
                    dt->shared->u.array.nelem > SIZE_MAX / dt->shared->u.array.dim[u])
                    HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, FAIL, "array element count overflows size_t");
                dt->shared->u.array.nelem *= dt->shared->u.array.dim[u];
            }

            /* Skip array dimension permutations, if version has them */
            if (version < H5O_DTYPE_VERSION_3) {
                if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, (dt->shared->u.array.ndims * 4), p_end))
                    HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
                *pp += dt->shared->u.array.ndims * 4;
            }

            /* Decode base type of array */
            if (NULL == (dt->shared->parent = H5T__alloc()))
                HGOTO_ERROR(H5E_DATATYPE, H5E_NOSPACE, FAIL, "memory allocation failed");
            *child = dt->shared->parent;
            break;

        case H5T_COMPLEX: {
            bool homogeneous;

            /*
             * Complex number datatypes...
             */

            /* Set whether the complex number datatype is homogeneous */
            homogeneous = (bool)(flags & 0x01);

            if (!homogeneous)
                HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                            "heterogeneous complex number datatypes are currently unsupported");

            /* Set the form of the complex number datatype */
            dt->shared->u.cplx.form = (H5T_complex_form_t)((flags >> 1) & 0x03);

            if (dt->shared->u.cplx.form != H5T_COMPLEX_RECTANGULAR)
                HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                            "only complex number datatypes in rectangular form are currently supported");

            /* Other bits of the flags beyond bits 0,1,2 should not be set */
            if ((flags >> 3) != 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL,
                            "invalid flag bits set for complex number datatype");

            /* Decode the base datatype of the complex number */
            if (NULL == (dt->shared->parent = H5T__alloc()))
                HGOTO_ERROR(H5E_DATATYPE, H5E_NOSPACE, FAIL,
                            "unable to allocate complex number base datatype");
            *child = dt->shared->parent;
            break;
        }

        case H5T_NO_CLASS:
        case H5T_NCLASSES:
        default:
            HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL, "unknown datatype class found");
    }

    /* A datatype with a child must be resumed once the child is decoded */
    if (*child)
        frame->phase = 1;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode_start() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_decode_resume
 *
 * Purpose:     Continues decoding the datatype of FRAME after one of its
 *              child datatypes was decoded.  For a compound datatype this
 *              may start the next member, returned in *child; otherwise
 *              *child is NULL and the datatype is complete.
 *
 * Return:      Non-negative on success/Negative on failure
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_decode_resume(unsigned *ioflags /*in,out*/, const uint8_t **pp, H5O_dtype_decode_frame_t *frame,
                         bool skip, const uint8_t *p_end, htri_t child_can_upgrade,
                         unsigned H5_ATTR_UNUSED child_upgraded_to, H5T_t **child /*out*/)
{
    H5T_t *dt        = frame->dt;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    *child = NULL;

    switch (dt->shared->type) {
        case H5T_COMPOUND: {
            unsigned memb_nr = dt->shared->u.compnd.nmembs; /* Member that was just decoded */
            H5T_t   *array_dt;                              /* Temporary pointer to the array datatype */

            if (frame->temp_type->shared->size == 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "type size can't be zero");
            /* Written to avoid overflow of offset + size on 32-bit size_t */
            frame->memb_offset = dt->shared->u.compnd.memb[memb_nr].offset;
            if (frame->memb_offset > dt->shared->size ||
                frame->temp_type->shared->size > (dt->shared->size - frame->memb_offset))
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL,
                            "member type extends outside its parent compound type");

            /* Upgrade the version if we can and it is necessary */
            if (child_can_upgrade && frame->temp_type->shared->version > frame->version) {
                frame->upgrade_to = frame->temp_type->shared->version;

                /* Pass "can_upgrade" flag down to parent type */
                frame->can_upgrade = true;
            }

            /* Go create the array datatype now, for older versions of the datatype message */
            if (frame->version == H5O_DTYPE_VERSION_1) {
                /* Check if this member is an array field */
                if (frame->ndims > 0) {
                    /* Validate decoded dims */
                    for (unsigned u = 0; u < frame->ndims; u++)
                        if (!(frame->dim[u] > 0))
                            HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL, "zero-sized dimension specified");

                    /* Create the array datatype for the field, which takes ownership of the
                     * base type on success */
                    if (NULL ==
                        (array_dt = H5T__array_create_adopt(frame->temp_type, frame->ndims, frame->dim)))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTREGISTER, FAIL,
                                    "unable to create array datatype");
                    frame->temp_type = array_dt;

                    /* The array member as a whole must fit in the parent compound */
                    if (frame->memb_offset > dt->shared->size ||
                        frame->temp_type->shared->size > (dt->shared->size - frame->memb_offset))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL,
                                    "member type extends outside its parent compound type");

                    /* Reset array version if NOCHANGE is specified (i.e. h5debug) */
                    if (*ioflags & H5O_DECODEIO_NOCHANGE)
                        frame->temp_type->shared->version = H5O_DTYPE_VERSION_1;
                    else {
                        /* Otherwise upgrade the compound version */
                        if (frame->upgrade_to < frame->temp_type->shared->version)
                            frame->upgrade_to = frame->temp_type->shared->version;

                        /* Set the return value to indicate that we should freely
                         * upgrade parent types */
                        frame->can_upgrade = true;
                    }
                }
            }

            /* Keep track of the maximum member version found */
            if (frame->temp_type->shared->version > frame->max_version)
                frame->max_version = frame->temp_type->shared->version;

            /* Set the "force conversion" flag if VL datatype fields exist in this
             * type or any component types
             */
            if (frame->temp_type->shared->force_conv == true)
                dt->shared->force_conv = true;

            /* Check if this field overlaps with a prior field
             * (probably indicates that the file is corrupt).  Each member's
             * offset + size was already checked to be <= dt->shared->size, so
             * the sums below cannot overflow.
             */
            if (memb_nr > 0 && frame->memb_offset < frame->max_memb_pos) {
                for (unsigned u = 0; u < memb_nr; u++)
                    if ((frame->memb_offset >= dt->shared->u.compnd.memb[u].offset &&
                         frame->memb_offset <
                             (dt->shared->u.compnd.memb[u].offset + dt->shared->u.compnd.memb[u].size)) ||
                        (frame->memb_offset < dt->shared->u.compnd.memb[u].offset &&
                         (frame->memb_offset + frame->temp_type->shared->size) >
                             dt->shared->u.compnd.memb[u].offset))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL,
                                    "member overlaps with previous member");
            }

            /* All checks passed: transfer ownership of the name and type to dt */
            dt->shared->u.compnd.memb[memb_nr].name = frame->memb_name;
            frame->memb_name                        = NULL;
            dt->shared->u.compnd.memb[memb_nr].size = frame->temp_type->shared->size;
            dt->shared->u.compnd.memb_size += frame->temp_type->shared->size;
            dt->shared->u.compnd.memb[memb_nr].type = frame->temp_type;
            frame->temp_type                        = NULL;

            /* Update the maximum member position covered */
            frame->max_memb_pos = MAX(frame->max_memb_pos, (dt->shared->u.compnd.memb[memb_nr].offset +
                                                            dt->shared->u.compnd.memb[memb_nr].size));

            dt->shared->u.compnd.nmembs++;

            /* Start the next member, if any */
            if (dt->shared->u.compnd.nmembs < frame->nmembs) {
                if (H5O__dtype_decode_compnd_member(pp, frame, skip, p_end) < 0)
                    HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "unable to decode compound member");
                *child = frame->temp_type;
                break;
            }

            /* Check if the compound type is packed */
            H5T__update_packed(dt);

            /* Upgrade the compound if requested */
            if (frame->version < frame->upgrade_to) {
                frame->version = frame->upgrade_to;
                if (H5T__upgrade_version(dt, frame->upgrade_to) < 0)
                    HGOTO_ERROR(H5E_DATATYPE, H5E_CANTSET, FAIL, "can't upgrade compound encoding version");
                frame->upgraded_to = frame->upgrade_to;
                /* We won't mark the message dirty since there were no
                 * errors in the file, simply type versions that we will no
                 * longer encode. */
            }

            /* Check that no member of this compound has a version greater
             * than the compound itself. */
            {
                unsigned old_version = frame->version;

                H5O_DTYPE_CHECK_VERSION(dt, frame->version, frame->max_version, ioflags, "compound", FAIL)
                if (frame->version > old_version)
                    frame->upgraded_to = frame->version;
            }
        } break;

        case H5T_ENUM: {
            unsigned nmembs = frame->nmembs;

            if (dt->shared->parent->shared->size != dt->shared->size)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADSIZE, FAIL, "ENUM datatype size does not match parent");

            /* Check if the parent of this enum has a version greater than the
             * enum itself. */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, dt->shared->parent->shared->version, ioflags,
                                           child_upgraded_to, "enum")

            /* Allocate name and value arrays (nmembs <= 65535, so the name table can't overflow) */
            if (nmembs > SIZE_MAX / dt->shared->parent->shared->size)
                HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, FAIL, "enum value table size overflows");
            if (NULL == (dt->shared->u.enumer.name = (char **)H5MM_calloc((size_t)nmembs * sizeof(char *))) ||
                NULL == (dt->shared->u.enumer.value =
                             (uint8_t *)H5MM_calloc((size_t)nmembs * dt->shared->parent->shared->size)))
                HGOTO_ERROR(H5E_RESOURCE, H5E_CANTALLOC, FAIL, "memory allocation failed");
            dt->shared->u.enumer.nalloc = nmembs;

            /* Names */
            for (dt->shared->u.enumer.nmembs = 0; dt->shared->u.enumer.nmembs < nmembs;
                 dt->shared->u.enumer.nmembs++) {

                size_t actual_name_length = 0; /* Actual length of name */

                /* Get the length of the enum name */
                if (!skip) {
                    /* There is a realistic buffer end, so check bounds */

                    size_t max = (size_t)(p_end - *pp + 1); /* Max possible name length */

                    actual_name_length = strnlen((const char *)*pp, max);
                    if (actual_name_length == max)
                        HGOTO_ERROR(H5E_OHDR, H5E_NOSPACE, FAIL, "enum name not null terminated");
                }
                else {
                    /* The buffer end can't be determined when it's an unbounded buffer
                     * passed via H5Tdecode(), so don't bounds check and hope for
                     * the best.
                     */
                    actual_name_length = strlen((const char *)*pp);
                }
                if (0 == actual_name_length)
                    HGOTO_ERROR(H5E_OHDR, H5E_BADSIZE, FAIL, "0 length enum name");

                if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, actual_name_length, p_end))
                    HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
                if (NULL == (frame->memb_name = H5MM_xstrdup((const char *)*pp)))
                    HGOTO_ERROR(H5E_RESOURCE, H5E_CANTCOPY, FAIL, "can't duplicate enum name string");

                /* Version 3 of the datatype message eliminated the padding to multiple of 8 bytes */
                if (frame->version >= H5O_DTYPE_VERSION_3) {
                    /* Advance past name, including null terminator */
                    if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, actual_name_length + 1, p_end))
                        HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL,
                                    "ran off end of input buffer while decoding");
                    *pp += actual_name_length + 1;
                }
                else {
                    /* Advance multiple of 8 w/ null terminator */
                    if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, ((actual_name_length + 8) / 8) * 8, p_end))
                        HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL,
                                    "ran off end of input buffer while decoding");
                    *pp += ((actual_name_length + 8) / 8) * 8;
                }

                /* Transfer ownership of the name to dt */
                dt->shared->u.enumer.name[dt->shared->u.enumer.nmembs] = frame->memb_name;
                frame->memb_name                                       = NULL;
            }
            if (dt->shared->u.enumer.nmembs != nmembs)
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "incorrect number of enum members decoded");

            /* Values */
            if (H5_IS_KNOWN_BUFFER_OVERFLOW(skip, *pp, (size_t)nmembs * dt->shared->parent->shared->size,
                                            p_end))
                HGOTO_ERROR(H5E_OHDR, H5E_OVERFLOW, FAIL, "ran off end of input buffer while decoding");
            H5MM_memcpy(dt->shared->u.enumer.value, *pp, (size_t)nmembs * dt->shared->parent->shared->size);
            *pp += (size_t)nmembs * dt->shared->parent->shared->size;
        } break;

        case H5T_VLEN:
            /* Check if the parent of this vlen has a version greater than the
             * vlen itself. */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, dt->shared->parent->shared->version, ioflags,
                                           child_upgraded_to, "vlen")

            dt->shared->force_conv = true;

            /* Mark location this type as undefined for now.  The caller function should
             * decide the location.  Only this type needs it: the parent was already set
             * when it was decoded. */
            if (H5T__vlen_set_loc(dt, NULL, H5T_LOC_BADLOC) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "invalid datatype location");
            break;

        case H5T_ARRAY: {
            size_t expected_size; /* for validating array datatype size consistency */

            /* Check for multiplication overflow */
            if (dt->shared->parent->shared->size > 0 &&
                dt->shared->u.array.nelem > SIZE_MAX / dt->shared->parent->shared->size)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL,
                            "array datatype size calculation would overflow");

            expected_size = dt->shared->parent->shared->size * dt->shared->u.array.nelem;

            /* Verify the stored size matches the calculated size */
            if (dt->shared->size != expected_size)
                HGOTO_ERROR(
                    H5E_DATATYPE, H5E_BADVALUE, FAIL,
                    "array datatype size mismatch: expected %zu (element_size=%zu * nelem=%zu), got %zu",
                    expected_size, dt->shared->parent->shared->size, dt->shared->u.array.nelem,
                    dt->shared->size);

            /* Check if the parent of this array has a version greater than the
             * array itself. */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, dt->shared->parent->shared->version, ioflags,
                                           child_upgraded_to, "array")

            /* There should be no array datatypes with version < 2. */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, H5O_DTYPE_VERSION_2, ioflags,
                                           MAX(child_upgraded_to, frame->upgraded_to), "array")

            /* Set the "force conversion" flag if a VL base datatype is used or
             * or if any components of the base datatype are VL types.
             */
            if (dt->shared->parent->shared->force_conv == true)
                dt->shared->force_conv = true;
            break;
        }

        case H5T_COMPLEX:
            /* The base type must be floating-point and the size must be twice its size */
            if (dt->shared->parent->shared->type != H5T_FLOAT)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADTYPE, FAIL,
                            "complex number base datatype is not floating-point");
            if (dt->shared->parent->shared->size > SIZE_MAX / 2 ||
                dt->shared->size != 2 * dt->shared->parent->shared->size)
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADSIZE, FAIL,
                            "complex number datatype size does not match base datatype");

            /* Check if the parent of this complex number type has a version greater
             * than the type itself.
             */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, dt->shared->parent->shared->version, ioflags,
                                           child_upgraded_to, "complex")

            /* There should be no complex number datatypes with version < 5. */
            H5O_DTYPE_CHECK_VERSION_PARENT(frame, dt, H5O_DTYPE_VERSION_5, ioflags,
                                           MAX(child_upgraded_to, frame->upgraded_to), "complex")
            break;

        case H5T_INTEGER:
        case H5T_FLOAT:
        case H5T_TIME:
        case H5T_STRING:
        case H5T_BITFIELD:
        case H5T_OPAQUE:
        case H5T_REFERENCE:
        case H5T_NO_CLASS:
        case H5T_NCLASSES:
        default:
            HGOTO_ERROR(H5E_DATATYPE, H5E_BADTYPE, FAIL, "datatype class has no child datatype");
    }

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode_resume() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_decode_helper
 *
 * Purpose:     Decodes a datatype.  Nested datatypes (compound members,
 *              enum, vlen, array and complex base types) are decoded
 *              iteratively with an explicit stack, so the nesting depth of
 *              the (untrusted) message does not consume C stack.
 *
 * Return:      true if we can upgrade the parent type's version even
 *                  with strict format checks
 *              false if we cannot
 *              NEGATIVE on failure
 *-------------------------------------------------------------------------
 */
static htri_t
H5O__dtype_decode_helper(unsigned *ioflags /*in,out*/, const uint8_t **pp, H5T_t *dt, bool skip,
                         const uint8_t *p_end)
{
    H5O_dtype_decode_frame_t  inline_stack[H5O_DTYPE_DECODE_INLINE_FRAMES];
    H5O_dtype_decode_frame_t *stack             = inline_stack;
    size_t                    depth             = 0;
    size_t                    alloc             = H5O_DTYPE_DECODE_INLINE_FRAMES;
    htri_t                    child_can_upgrade = false;
    unsigned                  child_upgraded_to = 0;
    htri_t                    ret_value         = false;

    FUNC_ENTER_PACKAGE

    assert(pp && *pp);
    assert(dt && dt->shared);

    if (H5O__dtype_decode_push(&stack, inline_stack, &depth, &alloc, dt) < 0)
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "can't push datatype decode frame");

    while (depth > 0) {
        H5O_dtype_decode_frame_t *frame  = &stack[depth - 1];
        H5T_t                    *cur_dt = frame->dt;
        H5T_t                    *child  = NULL; /* Child datatype that must be decoded next */

        if (frame->phase == 0) {
            if (H5O__dtype_decode_start(pp, frame, skip, p_end, &child) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "unable to decode datatype");
        }
        else if (H5O__dtype_decode_resume(ioflags, pp, frame, skip, p_end, child_can_upgrade,
                                          child_upgraded_to, &child) < 0)
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, FAIL, "unable to decode datatype");

        if (child) {
            /* The frame's phase was set to 1 already; the push invalidates 'frame' */
            if (H5O__dtype_decode_push(&stack, inline_stack, &depth, &alloc, child) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "can't push datatype decode frame");
            continue;
        }

        /* Check for numeric type w/unusual # of unused bits */
        if (H5T_is_numeric_with_unusual_unused_bits(cur_dt))
            /* Throw an error if the object header is not checksummed, unless the
             * H5F_RFIC_UNUSUAL_NUM_UNUSED_NUMERIC_BITS flag is set with
             * H5Pset_relax_file_integrity_checks() to suppress it.
             */
            if (!(*ioflags & H5O_DECODEIO_RFIC_UNUBNT))
                HGOTO_ERROR(H5E_DATATYPE, H5E_BADVALUE, FAIL,
                            "datatype has unusually large # of unused bits (prec = %zu bits, size = %zu "
                            "bytes), possibly corrupted file. See documentation for "
                            "H5Pset_relax_file_integrity_checks for details.",
                            cur_dt->shared->u.atomic.prec, cur_dt->shared->size);

        /* This datatype is complete: pop it and report to its parent */
        child_can_upgrade = (htri_t)frame->can_upgrade;
        child_upgraded_to = frame->upgraded_to;
        depth--;
        if (depth == 0) {
            ret_value = (htri_t)child_can_upgrade;
            break;
        }
    }

done:
    /* Cleanup on error */
    if (ret_value < 0) {
        /* Release the member names and types that their datatypes do not own yet */
        for (size_t k = depth; k > 0; k--) {
            size_t idx = k - 1;

            stack[idx].memb_name = (char *)H5MM_xfree(stack[idx].memb_name);
            if (stack[idx].temp_type) {
                if (H5T_close_real(stack[idx].temp_type) < 0)
                    HDONE_ERROR(H5E_DATATYPE, H5E_CANTRELEASE, FAIL, "can't release datatype info");
                stack[idx].temp_type = NULL;
            }
        }

        /* Release (reset) dt but do not free it - leave it as an empty datatype as was the case on
         * function entry */
        if (H5T__free(dt) < 0)
            HDONE_ERROR(H5E_DATATYPE, H5E_CANTRELEASE, FAIL, "can't release datatype info");
    }

    if (stack != inline_stack)
        H5MM_xfree(stack);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode_helper() */

/* Number of encode frames kept on the C stack before spilling to the heap */
#define H5O_DTYPE_ENCODE_INLINE_FRAMES 16

/* A datatype whose payload is still waiting for its child datatype(s) to be
 * encoded: an enum (names and values follow the parent) or a compound
 * (members follow the header).
 */
typedef struct H5O_dtype_encode_frame_t {
    const H5T_t *dt;            /* Enum or compound datatype */
    unsigned     next_memb;     /* Next compound member to encode */
    unsigned     offset_nbytes; /* Size needed to encode compound member offsets */
} H5O_dtype_encode_frame_t;

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_encode_start
 *
 * Purpose:	Encodes the header and class properties of one datatype.  If
 *		the datatype's next encoding step is its base datatype
 *		(vlen, array, complex, enum), returns it in *child.
 *		Compound members and enum names/values are encoded by
 *		H5O__dtype_encode_resume().
 *
 * Note:	When changing the format of a datatype (or adding a new one),
 *		remember to change the upgrade version callback
 *		(H5T_upgrade_version_cb).
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_encode_start(uint8_t **pp, const H5T_t *cur_dt, const H5T_t **child /*out*/)
{
    unsigned flags = 0;
    uint8_t *hdr   = (uint8_t *)*pp;
    unsigned i;
    size_t   n, z;
    herr_t   ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    /* check args */
    assert(pp && *pp);
    assert(cur_dt);

    *child = NULL;

    /* skip the type and class bit-field for now */
    *pp += 4;
    UINT32ENCODE(*pp, cur_dt->shared->size);

    switch (cur_dt->shared->type) {
        case H5T_INTEGER:
            /*
             * Integer datatypes...
             */
            switch (cur_dt->shared->u.atomic.order) {
                case H5T_ORDER_LE:
                    break; /*nothing */

                case H5T_ORDER_BE:
                    flags |= 0x01;
                    break;

                case H5T_ORDER_ERROR:
                case H5T_ORDER_VAX:
                case H5T_ORDER_MIXED:
                case H5T_ORDER_NONE:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "byte order is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.lsb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x02;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.msb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                case H5T_PAD_ONE:
                    flags |= 0x04;
                    break;

                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.u.i.sign) {
                case H5T_SGN_NONE:
                    break; /*nothing */

                case H5T_SGN_2:
                    flags |= 0x08;
                    break;

                case H5T_SGN_ERROR:
                case H5T_NSGN:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "sign scheme is not supported in file format yet");
            } /* end switch */

            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.offset);
            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.prec);
            break;

        case H5T_FLOAT:
            /*
             * Floating-point types...
             */
            switch (cur_dt->shared->u.atomic.order) {
                case H5T_ORDER_LE:
                    break; /*nothing*/

                case H5T_ORDER_BE:
                    flags |= 0x01;
                    break;

                case H5T_ORDER_VAX: /*turn on 1st and 6th (reserved before adding VAX) bits*/
                    flags |= 0x41;
                    assert(cur_dt->shared->version >= H5O_DTYPE_VERSION_3);
                    break;

                case H5T_ORDER_MIXED:
                case H5T_ORDER_ERROR:
                case H5T_ORDER_NONE:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "byte order is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.lsb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x02;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.msb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x04;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.u.f.pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x08;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.u.f.norm) {
                case H5T_NORM_NONE:
                    break; /*nothing */

                case H5T_NORM_MSBSET:
                    flags |= 0x10;
                    break;

                case H5T_NORM_IMPLIED:
                    flags |= 0x20;
                    break;

                case H5T_NORM_ERROR:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "normalization scheme is not supported in file format yet");
            } /* end switch */

            flags = (unsigned)(flags | ((cur_dt->shared->u.atomic.u.f.sign << 8) & 0xff00));
            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.offset);
            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.prec);
            assert(cur_dt->shared->u.atomic.u.f.epos <= 255);
            *(*pp)++ = (uint8_t)(cur_dt->shared->u.atomic.u.f.epos);
            assert(cur_dt->shared->u.atomic.u.f.esize <= 255);
            *(*pp)++ = (uint8_t)(cur_dt->shared->u.atomic.u.f.esize);
            assert(cur_dt->shared->u.atomic.u.f.mpos <= 255);
            *(*pp)++ = (uint8_t)(cur_dt->shared->u.atomic.u.f.mpos);
            assert(cur_dt->shared->u.atomic.u.f.msize <= 255);
            *(*pp)++ = (uint8_t)(cur_dt->shared->u.atomic.u.f.msize);
            UINT32ENCODE(*pp, cur_dt->shared->u.atomic.u.f.ebias);
            break;

        case H5T_TIME: /* Time datatypes...  */
            switch (cur_dt->shared->u.atomic.order) {
                case H5T_ORDER_LE:
                    break; /*nothing */

                case H5T_ORDER_BE:
                    flags |= 0x01;
                    break;

                case H5T_ORDER_VAX:
                case H5T_ORDER_MIXED:
                case H5T_ORDER_ERROR:
                case H5T_ORDER_NONE:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "byte order is not supported in file format yet");
            } /* end switch */
            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.prec);
            break;

        case H5T_STRING:
            /*
             * Character string types... (not fully implemented)
             */
            assert(cur_dt->shared->u.atomic.order == H5T_ORDER_NONE);
            assert(cur_dt->shared->u.atomic.prec == 8 * cur_dt->shared->size);
            assert(cur_dt->shared->u.atomic.offset == 0);
            assert(cur_dt->shared->u.atomic.lsb_pad == H5T_PAD_ZERO);
            assert(cur_dt->shared->u.atomic.msb_pad == H5T_PAD_ZERO);

            flags = (unsigned)(flags | (cur_dt->shared->u.atomic.u.s.pad & 0x0f));
            flags = (unsigned)(flags | ((((unsigned)cur_dt->shared->u.atomic.u.s.cset) & 0x0f) << 4));
            break;

        case H5T_BITFIELD:
            /*
             * Bitfield datatypes...
             */
            switch (cur_dt->shared->u.atomic.order) {
                case H5T_ORDER_LE:
                    break; /*nothing */

                case H5T_ORDER_BE:
                    flags |= 0x01;
                    break;

                case H5T_ORDER_VAX:
                case H5T_ORDER_MIXED:
                case H5T_ORDER_ERROR:
                case H5T_ORDER_NONE:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "byte order is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.lsb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x02;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            switch (cur_dt->shared->u.atomic.msb_pad) {
                case H5T_PAD_ZERO:
                    break; /*nothing */

                case H5T_PAD_ONE:
                    flags |= 0x04;
                    break;

                case H5T_PAD_ERROR:
                case H5T_PAD_BACKGROUND:
                case H5T_NPAD:
                default:
                    HGOTO_ERROR(H5E_DATATYPE, H5E_UNSUPPORTED, FAIL,
                                "bit padding is not supported in file format yet");
            } /* end switch */

            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.offset);
            UINT16ENCODE(*pp, cur_dt->shared->u.atomic.prec);
            break;

        case H5T_OPAQUE:
            /*
             * Opaque datatypes...  The tag is stored in a field which is a
             * multiple of eight characters and null padded (not necessarily
             * null terminated).
             */
            {
                size_t aligned;

                z       = strlen(cur_dt->shared->u.opaque.tag);
                aligned = (z + 7) & (H5T_OPAQUE_TAG_MAX - 8);
                flags   = (unsigned)(flags | aligned);
                H5MM_memcpy(*pp, cur_dt->shared->u.opaque.tag, MIN(z, aligned));
                for (n = MIN(z, aligned); n < aligned; n++)
                    (*pp)[n] = 0;
                *pp += aligned;
            }
            break;

        case H5T_COMPOUND:
            /* Members are encoded by H5O__dtype_encode_resume() */
            flags = cur_dt->shared->u.compnd.nmembs & 0xffff;
            break;

        case H5T_REFERENCE:
            flags |= (cur_dt->shared->u.atomic.u.r.rtype & 0x0f);
            if (cur_dt->shared->u.atomic.u.r.opaque)
                flags = (unsigned)(flags | (((unsigned)cur_dt->shared->u.atomic.u.r.version & 0x0f) << 4));
            break;

        case H5T_ENUM:
            /* Check that the version is at least as great as the parent */
            assert(cur_dt->shared->version >= cur_dt->shared->parent->shared->version);

            /*
             * Enumeration datatypes...
             */
            flags = cur_dt->shared->u.enumer.nmembs & 0xffff;

            /* Parent type, then names and values (see H5O__dtype_encode_resume()) */
            *child = cur_dt->shared->parent;
            break;

        case H5T_VLEN: /* Variable length datatypes...  */
            /* Check that the version is at least as great as the parent */
            assert(cur_dt->shared->version >= cur_dt->shared->parent->shared->version);

            flags |= (cur_dt->shared->u.vlen.type & 0x0f);
            if (cur_dt->shared->u.vlen.type == H5T_VLEN_STRING) {
                flags = (unsigned)(flags | (((unsigned)cur_dt->shared->u.vlen.pad & 0x0f) << 4));
                flags = (unsigned)(flags | (((unsigned)cur_dt->shared->u.vlen.cset & 0x0f) << 8));
            } /* end if */

            /* Encode base type of VL information */
            *child = cur_dt->shared->parent;
            break;

        case H5T_ARRAY: /* Array datatypes */
            /* Double-check the number of dimensions */
            assert(cur_dt->shared->u.array.ndims <= H5S_MAX_RANK);

            /* Check that the version is valid */
            assert(cur_dt->shared->version >= H5O_DTYPE_VERSION_2);

            /* Check that the version is at least as great as the parent */
            assert(cur_dt->shared->version >= cur_dt->shared->parent->shared->version);

            /* Encode the number of dimensions */
            assert(cur_dt->shared->u.array.ndims <= UCHAR_MAX);
            *(*pp)++ = (uint8_t)cur_dt->shared->u.array.ndims;

            /* Drop this information for Version 3 of the format */
            if (cur_dt->shared->version < H5O_DTYPE_VERSION_3) {
                /* Reserved */
                *(*pp)++ = '\0';
                *(*pp)++ = '\0';
                *(*pp)++ = '\0';
            } /* end if */

            /* Encode array dimensions */
            for (i = 0; i < (unsigned)cur_dt->shared->u.array.ndims; i++)
                UINT32ENCODE(*pp, cur_dt->shared->u.array.dim[i]);

            /* Drop this information for Version 3 of the format */
            if (cur_dt->shared->version < H5O_DTYPE_VERSION_3) {
                /* Encode 'fake' array dimension permutations */
                for (i = 0; i < (unsigned)cur_dt->shared->u.array.ndims; i++)
                    UINT32ENCODE(*pp, i);
            } /* end if */

            /* Encode base type of array's information */
            *child = cur_dt->shared->parent;
            break;

        case H5T_COMPLEX:
            /* Check that the version is valid */
            assert(cur_dt->shared->version >= H5O_DTYPE_VERSION_5);

            /* Check that the version is at least as great as the parent */
            assert(cur_dt->shared->version >= cur_dt->shared->parent->shared->version);

            if (cur_dt->shared->u.cplx.form != H5T_COMPLEX_RECTANGULAR)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTENCODE, FAIL,
                            "complex number datatypes not in rectangular form are currently unsupported");

            /* Store that complex number is homogeneous in first flag bit;
             * Currently, only homogeneous complex number datatypes are supported.
             */
            flags |= 0x01;

            /* Store complex number form in next two bits */
            flags = (unsigned)(flags | (((unsigned)cur_dt->shared->u.cplx.form & 0x03) << 1));

            /* Encode the base datatype of the complex number */
            *child = cur_dt->shared->parent;
            break;

        case H5T_NO_CLASS:
        case H5T_NCLASSES:
        default:
            /*nothing */
            break;
    } /* end switch */

    /* Encode the type's class, version and bit field */
    *hdr++ = (uint8_t)(((unsigned)(cur_dt->shared->type) & 0x0f) | (cur_dt->shared->version << 4));
    *hdr++ = (uint8_t)((flags >> 0) & 0xff);
    *hdr++ = (uint8_t)((flags >> 8) & 0xff);
    *hdr++ = (uint8_t)((flags >> 16) & 0xff);

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_encode_start() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_encode_resume
 *
 * Purpose:	Continues encoding the enum or compound datatype of FRAME after
 *		its base datatype (enum) or previous member (compound) was
 *		encoded.  For a compound datatype, encodes the next member's
 *		name and offset and returns the member's datatype in *child.
 *		*done is set when nothing is left to encode for the frame.
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_encode_resume(uint8_t **pp, H5O_dtype_encode_frame_t *frame, const H5T_t **child /*out*/,
                         bool *done /*out*/)
{
    const H5T_t *cur_dt    = frame->dt;
    unsigned     i;
    size_t       n, z;
    herr_t       ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE_NOERR

    *child = NULL;
    *done  = false;

    if (cur_dt->shared->type == H5T_ENUM) {
        /* Names, each a multiple of eight bytes */
        for (i = 0; i < cur_dt->shared->u.enumer.nmembs; i++) {
            /* Name */
            strcpy((char *)(*pp), cur_dt->shared->u.enumer.name[i]);

            /* Version 3 of the datatype message removed the padding to multiple of 8 bytes */
            n = strlen(cur_dt->shared->u.enumer.name[i]);
            if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
                *pp += n + 1;
            else {
                /* Pad to multiple of 8 bytes */
                for (z = n + 1; z % 8; z++)
                    (*pp)[z] = '\0';
                *pp += z;
            } /* end else */
        }     /* end for */

        /* Values */
        H5MM_memcpy(*pp, cur_dt->shared->u.enumer.value,
                    cur_dt->shared->u.enumer.nmembs * cur_dt->shared->parent->shared->size);
        *pp += cur_dt->shared->u.enumer.nmembs * cur_dt->shared->parent->shared->size;
        *done = true;
    }
    else {
        const H5T_cmemb_t *memb;

        assert(cur_dt->shared->type == H5T_COMPOUND);
        assert(frame->next_memb < cur_dt->shared->u.compnd.nmembs);
        memb = &cur_dt->shared->u.compnd.memb[frame->next_memb++];

        /* Sanity check */
        /* (compound datatypes w/array members must be encoded w/version >= 2) */
        assert(memb->type->shared->type != H5T_ARRAY || cur_dt->shared->version >= H5O_DTYPE_VERSION_2);

        /* Check that the version is at least as great as the member */
        assert(cur_dt->shared->version >= memb->type->shared->version);

        /* Name */
        strcpy((char *)(*pp), memb->name);

        /* Version 3 of the datatype message removed the padding to multiple of 8 bytes */
        n = strlen(memb->name);
        if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
            *pp += n + 1;
        else {
            /* Pad name to multiple of 8 bytes */
            for (z = n + 1; z % 8; z++)
                (*pp)[z] = '\0';
            *pp += z;
        } /* end else */

        /* Member offset */
        /* (starting with version 3 of the datatype message, use the minimum # of bytes required) */
        if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
            UINT32ENCODE_VAR(*pp, (uint32_t)memb->offset, frame->offset_nbytes);
        else
            UINT32ENCODE(*pp, memb->offset);

        /* If we don't have any array fields, write out the old style
         * member information, for better backward compatibility
         * Write out all zeros for the array information, though...
         */
        if (cur_dt->shared->version == H5O_DTYPE_VERSION_1) {
            unsigned j;

            /* Dimensionality */
            *(*pp)++ = 0;

            /* Reserved */
            *(*pp)++ = 0;
            *(*pp)++ = 0;
            *(*pp)++ = 0;

            /* Dimension permutation */
            UINT32ENCODE(*pp, 0);

            /* Reserved */
            UINT32ENCODE(*pp, 0);

            /* Dimensions */
            for (j = 0; j < 4; j++)
                UINT32ENCODE(*pp, 0);
        } /* end if */

        *child = memb->type;
        if (frame->next_memb == cur_dt->shared->u.compnd.nmembs)
            *done = true;
    }

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_encode_resume() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_encode_helper
 *
 * Purpose:	Encodes a datatype.  Nested datatypes are encoded iteratively
 *		with an explicit stack, so the nesting depth of the datatype
 *		does not consume C stack.
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_encode_helper(uint8_t **pp, const H5T_t *dt)
{
    H5O_dtype_encode_frame_t  inline_stack[H5O_DTYPE_ENCODE_INLINE_FRAMES];
    H5O_dtype_encode_frame_t *stack     = inline_stack;
    size_t                    depth     = 0;
    size_t                    alloc     = H5O_DTYPE_ENCODE_INLINE_FRAMES;
    const H5T_t              *cur_dt    = dt;
    herr_t                    ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    /* check args */
    assert(pp && *pp);
    assert(dt);

    while (cur_dt || depth > 0) {
        const H5T_t *child = NULL; /* Datatype to encode next */

        if (cur_dt) {
            if (H5O__dtype_encode_start(pp, cur_dt, &child) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTENCODE, FAIL, "unable to encode datatype");

            /* Enum and compound datatypes have more to encode after this step */
            if ((cur_dt->shared->type == H5T_ENUM) ||
                (cur_dt->shared->type == H5T_COMPOUND && cur_dt->shared->u.compnd.nmembs > 0)) {
                if (depth == alloc) {
                    H5O_dtype_encode_frame_t *new_stack;

                    if (alloc > SIZE_MAX / 2 / sizeof(H5O_dtype_encode_frame_t))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, FAIL, "datatype encode stack too large");

                    if (stack == inline_stack) {
                        if (NULL == (new_stack = (H5O_dtype_encode_frame_t *)H5MM_malloc(
                                         2 * alloc * sizeof(H5O_dtype_encode_frame_t))))
                            HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");
                        H5MM_memcpy(new_stack, inline_stack, depth * sizeof(H5O_dtype_encode_frame_t));
                    }
                    else if (NULL == (new_stack = (H5O_dtype_encode_frame_t *)H5MM_realloc(
                                          stack, 2 * alloc * sizeof(H5O_dtype_encode_frame_t))))
                        HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, FAIL, "memory allocation failed");

                    stack = new_stack;
                    alloc *= 2;
                }

                stack[depth].dt            = cur_dt;
                stack[depth].next_memb     = 0;
                stack[depth].offset_nbytes = 0;
                if (cur_dt->shared->type == H5T_COMPOUND)
                    stack[depth].offset_nbytes = H5VM_limit_enc_size((uint64_t)cur_dt->shared->size);
                depth++;
            }
        }
        else {
            bool frame_done;

            if (H5O__dtype_encode_resume(pp, &stack[depth - 1], &child, &frame_done) < 0)
                HGOTO_ERROR(H5E_DATATYPE, H5E_CANTENCODE, FAIL, "unable to encode datatype");
            if (frame_done)
                depth--;
        }

        cur_dt = child;
    }

done:
    if (stack != inline_stack)
        H5MM_xfree(stack);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_encode_helper() */

/*--------------------------------------------------------------------------
 NAME
    H5O__dtype_decode
 PURPOSE
    Decode a message and return a pointer to a memory struct
        with the decoded information
 USAGE
    void *H5O__dtype_decode(f, mesg_flags, p)
        H5F_t    *f;            IN: pointer to the HDF5 file struct
        H5O_t    *open_oh;      IN: pointer to the object header
        unsigned mesg_flags;    IN: Message flags to influence decoding
        unsigned *ioflags;      IN/OUT: flags for decoding
        size_t   p_size;        IN: size of buffer *p
        const uint8_t *p;       IN: the raw information buffer
 RETURNS
    Pointer to the new message in native order on success, NULL on failure
 DESCRIPTION
        This function decodes the "raw" disk form of a simple datatype message
        into a struct in memory native format.  The struct is allocated within this
        function using malloc() and is returned to the caller.
--------------------------------------------------------------------------*/
static void *
H5O__dtype_decode(H5F_t *f, H5O_t *open_oh, unsigned H5_ATTR_UNUSED mesg_flags, unsigned *ioflags /*in,out*/,
                  size_t p_size, const uint8_t *p)
{
    bool           skip;
    H5T_t         *dt        = NULL;
    const uint8_t *p_end     = NULL;
    void          *ret_value = NULL;

    FUNC_ENTER_PACKAGE

    assert(f);
    assert(p);

    /* Allocate datatype message */
    if (NULL == (dt = H5T__alloc()))
        HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, NULL, "memory allocation failed");

    /* If we are decoding a buffer from H5Tdecode(), we won't have the size
     * of the buffer and bounds checking will be impossible. In this case,
     * the library will have set p_size to SIZE_MAX and we can use that
     * as a signal to skip bounds checking.
     */
    skip = (p_size == SIZE_MAX ? true : false);
    if (skip)
        p_end = p;
    else
        p_end = p + p_size - 1;

    /* Indicate if the object header has a checksum, or if the
     * H5F_RFIC_UNUSUAL_NUM_UNUSED_NUMERIC_BITS flag is set */
    if (open_oh) {
        if (H5O_SIZEOF_CHKSUM_OH(open_oh) > 0 ||
            (f && (H5F_RFIC_FLAGS(f) & H5F_RFIC_UNUSUAL_NUM_UNUSED_NUMERIC_BITS)))
            *ioflags |= H5O_DECODEIO_RFIC_UNUBNT;
    }
    else
        /* Decode operations from non-object headers are assumed to be checksummed */
        *ioflags |= H5O_DECODEIO_RFIC_UNUBNT;

    /* Perform actual decode of message */
    if (H5O__dtype_decode_helper(ioflags, &p, dt, skip, p_end) < 0)
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTDECODE, NULL, "can't decode type");

    /* Set return value */
    ret_value = dt;

done:
    /* Cleanup on error */
    if (!ret_value)
        /* Free dt */
        if (H5T_close_real(dt) < 0)
            HDONE_ERROR(H5E_DATATYPE, H5E_CANTRELEASE, NULL, "can't release datatype info");

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_decode() */

/*--------------------------------------------------------------------------
 NAME
    H5O__dtype_encode
 PURPOSE
    Encode a simple datatype message
 USAGE
    herr_t H5O__dtype_encode(f, raw_size, p, mesg)
        H5F_t *f;	  IN: pointer to the HDF5 file struct
        size_t raw_size;	IN: size of the raw information buffer
        const uint8 *p;		IN: the raw information buffer
        const void *mesg;	IN: Pointer to the simple datatype struct
 RETURNS
    Non-negative on success/Negative on failure
 DESCRIPTION
        This function encodes the native memory form of the simple datatype
    message in the "raw" disk form.
--------------------------------------------------------------------------*/
static herr_t
H5O__dtype_encode(H5F_t H5_ATTR_UNUSED *f, uint8_t *p, const void *mesg)
{
    const H5T_t *dt        = (const H5T_t *)mesg;
    herr_t       ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    /* check args */
    assert(f);
    assert(p);
    assert(dt);

    /* encode */
    if (H5O__dtype_encode_helper(&p, dt) < 0)
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTENCODE, FAIL, "can't encode type");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_encode() */

/*--------------------------------------------------------------------------
 NAME
    H5O__dtype_copy
 PURPOSE
    Copies a message from MESG to DEST, allocating DEST if necessary.
 USAGE
    void *H5O__dtype_copy(mesg, dest)
        const void *mesg;	IN: Pointer to the source simple datatype
                                    struct
        const void *dest;	IN: Pointer to the destination simple
                                    datatype struct
 RETURNS
    Pointer to DEST on success, NULL on failure
 DESCRIPTION
        This function copies a native (memory) simple datatype message,
    allocating the destination structure if necessary.
--------------------------------------------------------------------------*/
static void *
H5O__dtype_copy(const void *_src, void *_dst)
{
    const H5T_t *src = (const H5T_t *)_src;
    H5T_t       *dst;
    void        *ret_value = NULL; /* Return value */

    FUNC_ENTER_PACKAGE

    /* check args */
    assert(src);

    /* Copy */
    if (NULL == (dst = H5T_copy(src, H5T_COPY_ALL)))
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, NULL, "can't copy type");

    /* Was result already allocated? */
    if (_dst) {
        *((H5T_t *)_dst) = *dst;
        dst              = H5FL_FREE(H5T_t, dst);
        dst              = (H5T_t *)_dst;
    } /* end if */

    /* Set return value */
    ret_value = dst;

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_copy() */

/*--------------------------------------------------------------------------
 NAME
    H5O__dtype_size
 PURPOSE
    Return the raw message size in bytes
 USAGE
    void *H5O__dtype_size(f, mesg)
        H5F_t *f;	  IN: pointer to the HDF5 file struct
        const void *mesg;     IN: Pointer to the source simple datatype struct
 RETURNS
    Size of message on success, 0 on failure
 DESCRIPTION
        This function returns the size of the raw simple datatype message on
    success.  (Not counting the message type or size fields, only the data
    portion of the message).  It doesn't take into account alignment.
--------------------------------------------------------------------------*/
static size_t
H5O__dtype_size(const H5F_t H5_ATTR_NDEBUG_UNUSED *f, const void *_mesg)
{
    const H5T_t  *inline_stack[16];
    const H5T_t **stack     = inline_stack;
    size_t        depth     = 0;
    size_t        alloc     = 16;
    const H5T_t  *cur_dt    = (const H5T_t *)_mesg;
    size_t        ret_value = 0; /* Return value */

    FUNC_ENTER_PACKAGE

    assert(f);
    assert(cur_dt);

    while (cur_dt) {
        const H5T_t *next = NULL; /* Datatype to size next */
        unsigned     u;           /* Local index variable */

        /* Set the common size information */
        ret_value += 4 + /* Type, class & flags */
                     4;  /* Size of datatype */

        /* Add in the property field length for each datatype class */
        switch (cur_dt->shared->type) {
            case H5T_INTEGER:
                ret_value += 4;
                break;

            case H5T_FLOAT:
                ret_value += 12;
                break;

            case H5T_TIME:
                ret_value += 2;
                break;

            case H5T_BITFIELD:
                ret_value += 4;
                break;

            case H5T_OPAQUE:
                ret_value += (strlen(cur_dt->shared->u.opaque.tag) + 7) & (H5T_OPAQUE_TAG_MAX - 8);
                break;

            case H5T_COMPOUND: {
                unsigned offset_nbytes; /* Size needed to encode member offsets */

                /* Compute the # of bytes required to store a member offset */
                offset_nbytes = H5VM_limit_enc_size((uint64_t)cur_dt->shared->size);

                /* Compute the total size needed to encode compound datatype */
                for (u = 0; u < cur_dt->shared->u.compnd.nmembs; u++) {
                    size_t name_len; /* Length of field's name */

                    /* Get length of field's name */
                    name_len = strlen(cur_dt->shared->u.compnd.memb[u].name);

                    /* Versions of the format >= 3 don't pad out the name */
                    if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
                        ret_value += name_len + 1;
                    else
                        ret_value += ((name_len + 8) / 8) * 8;

                    /* (starting with version 3 of the datatype message, use the minimum # of bytes
                     * required) */
                    if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
                        ret_value += offset_nbytes; /*member offset*/
                    else if (cur_dt->shared->version == H5O_DTYPE_VERSION_2)
                        ret_value += 4; /*member offset*/
                    else
                        ret_value += 4 + /*member offset*/
                                     1 + /*dimensionality*/
                                     3 + /*reserved*/
                                     4 + /*permutation*/
                                     4 + /*reserved*/
                                     16; /*dimensions*/

                    /* Member 0 is sized next; the others wait on the stack, last one deepest */
                    if (u > 0) {
                        if (depth == alloc) {
                            const H5T_t **new_stack;

                            if (alloc > SIZE_MAX / 2 / sizeof(const H5T_t *))
                                HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, 0, "datatype size stack too large");

                            if (stack == inline_stack) {
                                if (NULL == (new_stack = (const H5T_t **)H5MM_malloc(
                                                 2 * alloc * sizeof(const H5T_t *))))
                                    HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, 0, "memory allocation failed");
                                H5MM_memcpy(new_stack, inline_stack, depth * sizeof(const H5T_t *));
                            }
                            else if (NULL == (new_stack = (const H5T_t **)H5MM_realloc(
                                                  stack, 2 * alloc * sizeof(const H5T_t *))))
                                HGOTO_ERROR(H5E_RESOURCE, H5E_NOSPACE, 0, "memory allocation failed");

                            stack = new_stack;
                            alloc *= 2;
                        }
                        stack[depth++] = cur_dt->shared->u.compnd.memb[u].type;
                    }
                } /* end for */

                if (cur_dt->shared->u.compnd.nmembs > 0)
                    next = cur_dt->shared->u.compnd.memb[0].type;
            } break;

            case H5T_ENUM:
                for (u = 0; u < cur_dt->shared->u.enumer.nmembs; u++) {
                    size_t name_len; /* Length of field's name */

                    /* Get length of field's name */
                    name_len = strlen(cur_dt->shared->u.enumer.name[u]);

                    /* Versions of the format >= 3 don't pad out the name */
                    if (cur_dt->shared->version >= H5O_DTYPE_VERSION_3)
                        ret_value += name_len + 1;
                    else
                        ret_value += ((name_len + 8) / 8) * 8;
                } /* end for */
                ret_value += cur_dt->shared->u.enumer.nmembs * cur_dt->shared->parent->shared->size;
                next = cur_dt->shared->parent;
                break;

            case H5T_VLEN:
                next = cur_dt->shared->parent;
                break;

            case H5T_ARRAY:
                ret_value += 1; /* ndims */
                if (cur_dt->shared->version < H5O_DTYPE_VERSION_3)
                    ret_value += 3;                                 /* reserved bytes*/
                ret_value += 4 * cur_dt->shared->u.array.ndims;     /* dimensions */
                if (cur_dt->shared->version < H5O_DTYPE_VERSION_3)
                    ret_value += 4 * cur_dt->shared->u.array.ndims; /* dimension permutations */
                next = cur_dt->shared->parent;
                break;

            case H5T_COMPLEX:
                next = cur_dt->shared->parent;
                break;

            case H5T_NO_CLASS:
            case H5T_STRING:
            case H5T_REFERENCE:
            case H5T_NCLASSES:
            default:
                /*no properties */
                break;
        } /* end switch */

        cur_dt = next;
        if (!cur_dt && depth > 0)
            cur_dt = stack[--depth];
    }

done:
    if (stack != inline_stack)
        H5MM_xfree(stack);

    FUNC_LEAVE_NOAPI(ret_value)
} /* H5O__dtype_size() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_reset
 *
 * Purpose:	Frees resources within a message, but doesn't free
 *		the message itself.
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_reset(void *_mesg)
{
    H5T_t *dt = (H5T_t *)_mesg;

    FUNC_ENTER_PACKAGE_NOERR

    if (dt)
        H5T__free(dt);

    FUNC_LEAVE_NOAPI(SUCCEED)
} /* end H5O__dtype_reset() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_free
 *
 * Purpose:	Frees the message
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_free(void *mesg)
{
    herr_t ret_value = SUCCEED; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Sanity check */
    assert(mesg);

    /* Release the datatype */
    if (H5T_close_real((H5T_t *)mesg) < 0)
        HGOTO_ERROR(H5E_OHDR, H5E_CANTFREE, FAIL, "unable to free datatype");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_free() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_set_share
 *
 * Purpose:	Copies sharing information from SH into the message.
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_set_share(void *_mesg /*in,out*/, const H5O_shared_t *sh)
{
    H5T_t *dt        = (H5T_t *)_mesg;
    herr_t ret_value = SUCCEED;

    FUNC_ENTER_PACKAGE

    assert(dt);
    assert(sh);

    /* Make sure the shared message location is initialized, so that it
     * either has valid sharing information or is set to 0.
     */
    assert(sh->type <= H5O_SHARE_TYPE_HERE);

    /* Make sure we're not sharing a committed type in the heap */
    assert(sh->type == H5O_SHARE_TYPE_COMMITTED ||
           (dt->shared->state != H5T_STATE_OPEN && dt->shared->state != H5T_STATE_NAMED));

    /* Copy the shared information */
    if (H5O_set_shared(&(dt->sh_loc), sh) < 0)
        HGOTO_ERROR(H5E_OHDR, H5E_CANTCOPY, FAIL, "unable to copy shared message info");

    /* If this is now a committed datatype, set its state properly. */
    if (sh->type == H5O_SHARE_TYPE_COMMITTED) {
        dt->shared->state = H5T_STATE_NAMED;

        /* Set up the object location for the datatype also */
        if (H5O_loc_reset(&(dt->oloc)) < 0)
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "unable to reset location");
        dt->oloc.file = sh->file;
        dt->oloc.addr = sh->u.loc.oh_addr;
    } /* end if */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_set_share() */

/*-------------------------------------------------------------------------
 * Function:	H5O__dtype_can_share
 *
 * Purpose:	Determines if this datatype is allowed to be shared or
 *              not.  Immutable datatypes or datatypes that are already
 *              shared cannot be shared (again).
 *
 * Return:	true if datatype can be shared
 *              false if datatype may not shared
 *              Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static htri_t
H5O__dtype_can_share(const void *_mesg)
{
    const H5T_t *mesg = (const H5T_t *)_mesg;
    htri_t       tri_ret;
    htri_t       ret_value = true;

    FUNC_ENTER_PACKAGE

    assert(mesg);

    /* Don't share immutable datatypes */
    if ((tri_ret = H5T_is_immutable(mesg)) > 0)
        HGOTO_DONE(false);
    else if (tri_ret < 0)
        HGOTO_ERROR(H5E_OHDR, H5E_BADTYPE, FAIL, "can't tell if datatype is immutable");

    /* Don't share committed datatypes */
    if ((tri_ret = H5T_is_named(mesg)) > 0)
        HGOTO_DONE(false);
    else if (tri_ret < 0)
        HGOTO_ERROR(H5E_OHDR, H5E_BADTYPE, FAIL, "can't tell if datatype is shared");

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_can_share() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_pre_copy_file
 *
 * Purpose:     Perform any necessary actions before copying message between
 *              files
 *
 * Return:      Success:        Non-negative
 *
 *              Failure:        Negative
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_pre_copy_file(H5F_t *file_src, const void *mesg_src, bool H5_ATTR_UNUSED *deleted,
                         const H5O_copy_t *cpy_info, void *_udata)
{
    const H5T_t        *dt_src    = (const H5T_t *)mesg_src;      /* Source datatype */
    H5D_copy_file_ud_t *udata     = (H5D_copy_file_ud_t *)_udata; /* Dataset copying user data */
    herr_t              ret_value = SUCCEED;                      /* Return value */

    FUNC_ENTER_PACKAGE

    /* check args */
    assert(file_src);
    assert(dt_src);
    assert(cpy_info);
    assert(cpy_info->file_dst);

    /* Check to ensure that the version of the message to be copied does not exceed
       the message version as indicated by the destination file's high bound */
    if (dt_src->shared->version > H5O_dtype_ver_bounds[H5F_HIGH_BOUND(cpy_info->file_dst)])
        HGOTO_ERROR(H5E_OHDR, H5E_BADRANGE, FAIL, "datatype message version out of bounds");

    /* If the user data is non-NULL, assume we are copying a dataset
     * and check if we need to make a copy of the datatype for later in
     * the object copying process.  (We currently only need to make a copy
     * of the datatype if it's a vlen or reference datatype, or if the layout
     * message is an early version, but since the layout information isn't
     * available here, we just make a copy in all situations)
     */
    if (udata) {
        /* Create a memory copy of the variable-length datatype */
        if (NULL == (udata->src_dtype = H5T_copy(dt_src, H5T_COPY_TRANSIENT)))
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "unable to copy");

        /* Set the location of the source datatype to describe the disk form of the data */
        if (H5T_set_loc(udata->src_dtype, H5F_VOL_OBJ(file_src), H5T_LOC_DISK) < 0)
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "cannot mark datatype on disk");
    } /* end if */

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_pre_copy_file() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_copy_file
 *
 * Purpose:     Copy a native datatype message from one file to another.
 *
 * Return:      Success:        Native copy of message
 *              Failure:        NULL
 *
 *-------------------------------------------------------------------------
 */
static void *
H5O__dtype_copy_file(H5F_t H5_ATTR_UNUSED *file_src, const H5O_msg_class_t *mesg_type, void *native_src,
                     H5F_t *file_dst, bool H5_ATTR_UNUSED *recompute_size,
                     H5O_copy_t H5_ATTR_UNUSED *cpy_info, void H5_ATTR_UNUSED *udata)
{
    H5T_t *dst_mesg;         /* Destination datatype */
    void  *ret_value = NULL; /* Return value */

    FUNC_ENTER_PACKAGE

    /* Perform a normal copy of the object header message */
    if (NULL == (dst_mesg = (H5T_t *)H5O__dtype_copy(native_src, NULL)))
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, NULL, "unable to copy");

    /* The datatype will be in the new file; set its location. */
    if (H5T_set_loc(dst_mesg, H5F_VOL_OBJ(file_dst), H5T_LOC_DISK) < 0)
        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, NULL, "unable to set location");

    ret_value = dst_mesg;

done:
    if (NULL == ret_value)
        H5O_msg_free(mesg_type->id, dst_mesg);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_copy_file() */

/*-------------------------------------------------------------------------
 * Function:    H5O__dtype_shared_post_copy_upd
 *
 * Purpose:     Update a message after the shared message operations
 *              during the post-copy loop
 *
 * Return:      Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
static herr_t
H5O__dtype_shared_post_copy_upd(const H5O_loc_t H5_ATTR_UNUSED *src_oloc, const void H5_ATTR_UNUSED *mesg_src,
                                H5O_loc_t H5_ATTR_UNUSED *dst_oloc, void *mesg_dst,
                                H5O_copy_t H5_ATTR_UNUSED *cpy_info)
{
    H5T_t *dt_dst    = (H5T_t *)mesg_dst; /* Destination datatype */
    herr_t ret_value = SUCCEED;           /* Return value */

    FUNC_ENTER_PACKAGE

    if (dt_dst->sh_loc.type == H5O_SHARE_TYPE_COMMITTED) {
        assert(H5T_is_named(dt_dst));
        if (H5O_loc_reset(&(dt_dst->oloc)) < 0)
            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTINIT, FAIL, "unable to reset location");
        dt_dst->oloc.file = dt_dst->sh_loc.file;
        dt_dst->oloc.addr = dt_dst->sh_loc.u.loc.oh_addr;
    } /* end if */
    else
        assert(!H5T_is_named(dt_dst));

done:
    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5O__dtype_shared_post_copy_upd */

/*--------------------------------------------------------------------------
 NAME
    H5O__dtype_debug
 PURPOSE
    Prints debugging information for a message
 USAGE
    void *H5O__dtype_debug(f, mesg, stream, indent, fwidth)
        H5F_t *f;		IN: pointer to the HDF5 file struct
        const void *mesg;	IN: Pointer to the source simple datatype
                                    struct
        FILE *stream;		IN: Pointer to the stream for output data
        int indent;		IN: Amount to indent information by
        int fwidth;		IN: Field width (?)
 RETURNS
    Non-negative on success/Negative on failure
 DESCRIPTION
        This function prints debugging output to the stream passed as a
    parameter.
--------------------------------------------------------------------------*/
static herr_t
H5O__dtype_debug(H5F_t *f, const void *mesg, FILE *stream, int indent, int fwidth)
{
    const H5T_t *dt = (const H5T_t *)mesg;
    const char  *s;
    char         buf[256];
    unsigned     i;
    size_t       k;

    FUNC_ENTER_PACKAGE_NOERR

    /* check args */
    assert(f);
    assert(dt);
    assert(stream);
    assert(indent >= 0);
    assert(fwidth >= 0);

    switch (dt->shared->type) {
        case H5T_INTEGER:
            s = "integer";
            break;

        case H5T_FLOAT:
            s = "floating-point";
            break;

        case H5T_TIME:
            s = "date and time";
            break;

        case H5T_STRING:
            s = "text string";
            break;

        case H5T_BITFIELD:
            s = "bit field";
            break;

        case H5T_OPAQUE:
            s = "opaque";
            break;

        case H5T_COMPOUND:
            s = "compound";
            break;

        case H5T_REFERENCE:
            s = "reference";
            break;

        case H5T_ENUM:
            s = "enum";
            break;

        case H5T_ARRAY:
            s = "array";
            break;

        case H5T_VLEN:
            s = "vlen";
            break;

        case H5T_COMPLEX:
            s = "complex number";
            break;

        case H5T_NO_CLASS:
        case H5T_NCLASSES:
        default:
            snprintf(buf, sizeof(buf), "H5T_CLASS_%d", (int)(dt->shared->type));
            s = buf;
            break;
    } /* end switch */
    fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Type class:", s);

    fprintf(stream, "%*s%-*s %lu byte%s\n", indent, "", fwidth, "Size:", (unsigned long)(dt->shared->size),
            1 == dt->shared->size ? "" : "s");

    fprintf(stream, "%*s%-*s %u\n", indent, "", fwidth, "Version:", dt->shared->version);

    if (H5T_COMPOUND == dt->shared->type) {
        fprintf(stream, "%*s%-*s %u\n", indent, "", fwidth,
                "Number of members:", dt->shared->u.compnd.nmembs);
        for (i = 0; i < dt->shared->u.compnd.nmembs; i++) {
            snprintf(buf, sizeof(buf), "Member %u:", i);
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, buf, dt->shared->u.compnd.memb[i].name);
            fprintf(stream, "%*s%-*s %lu\n", indent + 3, "", MAX(0, fwidth - 3),
                    "Byte offset:", (unsigned long)(dt->shared->u.compnd.memb[i].offset));
            H5O__dtype_debug(f, dt->shared->u.compnd.memb[i].type, stream, indent + 3, MAX(0, fwidth - 3));
        } /* end for */
    }     /* end if */
    else if (H5T_ENUM == dt->shared->type) {
        fprintf(stream, "%*s%s\n", indent, "", "Base type:");
        H5O__dtype_debug(f, dt->shared->parent, stream, indent + 3, MAX(0, fwidth - 3));
        fprintf(stream, "%*s%-*s %u\n", indent, "", fwidth,
                "Number of members:", dt->shared->u.enumer.nmembs);
        for (i = 0; i < dt->shared->u.enumer.nmembs; i++) {
            snprintf(buf, sizeof(buf), "Member %u:", i);
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, buf, dt->shared->u.enumer.name[i]);
            fprintf(stream, "%*s%-*s 0x", indent, "", fwidth, "Raw bytes of value:");
            for (k = 0; k < dt->shared->parent->shared->size; k++)
                fprintf(stream, "%02x",
                        (unsigned)*((uint8_t *)dt->shared->u.enumer.value +
                                    (i * dt->shared->parent->shared->size) + k));
            fprintf(stream, "\n");
        } /* end for */
    }     /* end else if */
    else if (H5T_OPAQUE == dt->shared->type) {
        fprintf(stream, "%*s%-*s \"%s\"\n", indent, "", fwidth, "Tag:", dt->shared->u.opaque.tag);
    } /* end else if */
    else if (H5T_REFERENCE == dt->shared->type) {
        fprintf(stream, "%*s%-*s\n", indent, "", fwidth, "Fix dumping reference types!");
    } /* end else if */
    else if (H5T_STRING == dt->shared->type) {
        switch (dt->shared->u.atomic.u.s.cset) {
            case H5T_CSET_ASCII:
                s = "ASCII";
                break;

            case H5T_CSET_UTF8:
                s = "UTF-8";
                break;

            case H5T_CSET_RESERVED_2:
            case H5T_CSET_RESERVED_3:
            case H5T_CSET_RESERVED_4:
            case H5T_CSET_RESERVED_5:
            case H5T_CSET_RESERVED_6:
            case H5T_CSET_RESERVED_7:
            case H5T_CSET_RESERVED_8:
            case H5T_CSET_RESERVED_9:
            case H5T_CSET_RESERVED_10:
            case H5T_CSET_RESERVED_11:
            case H5T_CSET_RESERVED_12:
            case H5T_CSET_RESERVED_13:
            case H5T_CSET_RESERVED_14:
            case H5T_CSET_RESERVED_15:
                snprintf(buf, sizeof(buf), "H5T_CSET_RESERVED_%d", (int)(dt->shared->u.atomic.u.s.cset));
                s = buf;
                break;

            case H5T_CSET_ERROR:
            default:
                snprintf(buf, sizeof(buf), "Unknown character set: %d", (int)(dt->shared->u.atomic.u.s.cset));
                s = buf;
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Character Set:", s);

        switch (dt->shared->u.atomic.u.s.pad) {
            case H5T_STR_NULLTERM:
                s = "NULL Terminated";
                break;

            case H5T_STR_NULLPAD:
                s = "NULL Padded";
                break;

            case H5T_STR_SPACEPAD:
                s = "Space Padded";
                break;

            case H5T_STR_RESERVED_3:
            case H5T_STR_RESERVED_4:
            case H5T_STR_RESERVED_5:
            case H5T_STR_RESERVED_6:
            case H5T_STR_RESERVED_7:
            case H5T_STR_RESERVED_8:
            case H5T_STR_RESERVED_9:
            case H5T_STR_RESERVED_10:
            case H5T_STR_RESERVED_11:
            case H5T_STR_RESERVED_12:
            case H5T_STR_RESERVED_13:
            case H5T_STR_RESERVED_14:
            case H5T_STR_RESERVED_15:
                snprintf(buf, sizeof(buf), "H5T_STR_RESERVED_%d", (int)(dt->shared->u.atomic.u.s.pad));
                s = buf;
                break;

            case H5T_STR_ERROR:
            default:
                snprintf(buf, sizeof(buf), "Unknown string padding: %d", (int)(dt->shared->u.atomic.u.s.pad));
                s = buf;
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "String Padding:", s);
    } /* end else if */
    else if (H5T_VLEN == dt->shared->type) {
        switch (dt->shared->u.vlen.type) {
            case H5T_VLEN_SEQUENCE:
                s = "sequence";
                break;

            case H5T_VLEN_STRING:
                s = "string";
                break;

            case H5T_VLEN_BADTYPE:
            case H5T_VLEN_MAXTYPE:
            default:
                snprintf(buf, sizeof(buf), "H5T_VLEN_%d", dt->shared->u.vlen.type);
                s = buf;
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Vlen type:", s);

        switch (dt->shared->u.vlen.loc) {
            case H5T_LOC_MEMORY:
                s = "memory";
                break;

            case H5T_LOC_DISK:
                s = "disk";
                break;

            case H5T_LOC_BADLOC:
            case H5T_LOC_MAXLOC:
            default:
                snprintf(buf, sizeof(buf), "H5T_LOC_%d", (int)dt->shared->u.vlen.loc);
                s = buf;
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Location:", s);

        /* Extra information for VL-strings */
        if (dt->shared->u.vlen.type == H5T_VLEN_STRING) {
            switch (dt->shared->u.vlen.cset) {
                case H5T_CSET_ASCII:
                    s = "ASCII";
                    break;

                case H5T_CSET_UTF8:
                    s = "UTF-8";
                    break;

                case H5T_CSET_RESERVED_2:
                case H5T_CSET_RESERVED_3:
                case H5T_CSET_RESERVED_4:
                case H5T_CSET_RESERVED_5:
                case H5T_CSET_RESERVED_6:
                case H5T_CSET_RESERVED_7:
                case H5T_CSET_RESERVED_8:
                case H5T_CSET_RESERVED_9:
                case H5T_CSET_RESERVED_10:
                case H5T_CSET_RESERVED_11:
                case H5T_CSET_RESERVED_12:
                case H5T_CSET_RESERVED_13:
                case H5T_CSET_RESERVED_14:
                case H5T_CSET_RESERVED_15:
                    snprintf(buf, sizeof(buf), "H5T_CSET_RESERVED_%d", (int)(dt->shared->u.vlen.cset));
                    s = buf;
                    break;

                case H5T_CSET_ERROR:
                default:
                    snprintf(buf, sizeof(buf), "Unknown character set: %d", (int)(dt->shared->u.vlen.cset));
                    s = buf;
                    break;
            } /* end switch */
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Character Set:", s);

            switch (dt->shared->u.vlen.pad) {
                case H5T_STR_NULLTERM:
                    s = "NULL Terminated";
                    break;

                case H5T_STR_NULLPAD:
                    s = "NULL Padded";
                    break;

                case H5T_STR_SPACEPAD:
                    s = "Space Padded";
                    break;

                case H5T_STR_RESERVED_3:
                case H5T_STR_RESERVED_4:
                case H5T_STR_RESERVED_5:
                case H5T_STR_RESERVED_6:
                case H5T_STR_RESERVED_7:
                case H5T_STR_RESERVED_8:
                case H5T_STR_RESERVED_9:
                case H5T_STR_RESERVED_10:
                case H5T_STR_RESERVED_11:
                case H5T_STR_RESERVED_12:
                case H5T_STR_RESERVED_13:
                case H5T_STR_RESERVED_14:
                case H5T_STR_RESERVED_15:
                    snprintf(buf, sizeof(buf), "H5T_STR_RESERVED_%d", (int)(dt->shared->u.vlen.pad));
                    s = buf;
                    break;

                case H5T_STR_ERROR:
                default:
                    snprintf(buf, sizeof(buf), "Unknown string padding: %d", (int)(dt->shared->u.vlen.pad));
                    s = buf;
                    break;
            } /* end switch */
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "String Padding:", s);
        } /* end if */
    }     /* end else if */
    else if (H5T_ARRAY == dt->shared->type) {
        fprintf(stream, "%*s%-*s %u\n", indent, "", fwidth, "Rank:", dt->shared->u.array.ndims);
        fprintf(stream, "%*s%-*s {", indent, "", fwidth, "Dim Size:");
        for (i = 0; i < dt->shared->u.array.ndims; i++)
            fprintf(stream, "%s%u", (i ? ", " : ""), (unsigned)dt->shared->u.array.dim[i]);
        fprintf(stream, "}\n");
        fprintf(stream, "%*s%s\n", indent, "", "Base type:");
        H5O__dtype_debug(f, dt->shared->parent, stream, indent + 3, MAX(0, fwidth - 3));
    } /* end else if */
    else if (H5T_COMPLEX == dt->shared->type) {
        switch (dt->shared->u.cplx.form) {
            case H5T_COMPLEX_RECTANGULAR:
                fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Form:", "rectangular");
                break;
            case H5T_COMPLEX_POLAR:
                fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Form:", "polar");
                break;
            case H5T_COMPLEX_EXPONENTIAL:
                fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Form:", "exponential");
                break;
            default:
                fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Form:", "invalid");
                break;
        }

        fprintf(stream, "%*s%s\n", indent, "", "Base type:");
        H5O__dtype_debug(f, dt->shared->parent, stream, indent + 3, MAX(0, fwidth - 3));
    }
    else {
        switch (dt->shared->u.atomic.order) {
            case H5T_ORDER_LE:
                s = "little endian";
                break;

            case H5T_ORDER_BE:
                s = "big endian";
                break;

            case H5T_ORDER_VAX:
                s = "VAX";
                break;

            case H5T_ORDER_NONE:
                s = "none";
                break;

            case H5T_ORDER_MIXED:
                s = "mixed";
                break;

            case H5T_ORDER_ERROR:
            default:
                snprintf(buf, sizeof(buf), "H5T_ORDER_%d", dt->shared->u.atomic.order);
                s = buf;
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Byte order:", s);

        fprintf(stream, "%*s%-*s %lu bit%s\n", indent, "", fwidth,
                "Precision:", (unsigned long)(dt->shared->u.atomic.prec),
                1 == dt->shared->u.atomic.prec ? "" : "s");

        fprintf(stream, "%*s%-*s %lu bit%s\n", indent, "", fwidth,
                "Offset:", (unsigned long)(dt->shared->u.atomic.offset),
                1 == dt->shared->u.atomic.offset ? "" : "s");

        switch (dt->shared->u.atomic.lsb_pad) {
            case H5T_PAD_ZERO:
                s = "zero";
                break;

            case H5T_PAD_ONE:
                s = "one";
                break;

            case H5T_PAD_BACKGROUND:
                s = "background";
                break;

            case H5T_PAD_ERROR:
            case H5T_NPAD:
            default:
                s = "pad?";
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Low pad type:", s);

        switch (dt->shared->u.atomic.msb_pad) {
            case H5T_PAD_ZERO:
                s = "zero";
                break;

            case H5T_PAD_ONE:
                s = "one";
                break;

            case H5T_PAD_BACKGROUND:
                s = "background";
                break;

            case H5T_PAD_ERROR:
            case H5T_NPAD:
            default:
                s = "pad?";
                break;
        } /* end switch */
        fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "High pad type:", s);

        if (H5T_FLOAT == dt->shared->type) {
            switch (dt->shared->u.atomic.u.f.pad) {
                case H5T_PAD_ZERO:
                    s = "zero";
                    break;

                case H5T_PAD_ONE:
                    s = "one";
                    break;

                case H5T_PAD_BACKGROUND:
                    s = "background";
                    break;

                case H5T_PAD_ERROR:
                case H5T_NPAD:
                default:
                    if (dt->shared->u.atomic.u.f.pad < 0)
                        snprintf(buf, sizeof(buf), "H5T_PAD_%d", -(dt->shared->u.atomic.u.f.pad));
                    else
                        snprintf(buf, sizeof(buf), "bit-%d", dt->shared->u.atomic.u.f.pad);
                    s = buf;
                    break;
            } /* end switch */
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Internal pad type:", s);

            switch (dt->shared->u.atomic.u.f.norm) {
                case H5T_NORM_IMPLIED:
                    s = "implied";
                    break;

                case H5T_NORM_MSBSET:
                    s = "msb set";
                    break;

                case H5T_NORM_NONE:
                    s = "none";
                    break;

                case H5T_NORM_ERROR:
                default:
                    snprintf(buf, sizeof(buf), "H5T_NORM_%d", (int)(dt->shared->u.atomic.u.f.norm));
                    s = buf;
            } /* end switch */
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Normalization:", s);

            fprintf(stream, "%*s%-*s %lu\n", indent, "", fwidth,
                    "Sign bit location:", (unsigned long)(dt->shared->u.atomic.u.f.sign));

            fprintf(stream, "%*s%-*s %lu\n", indent, "", fwidth,
                    "Exponent location:", (unsigned long)(dt->shared->u.atomic.u.f.epos));

            fprintf(stream, "%*s%-*s 0x%08lx\n", indent, "", fwidth,
                    "Exponent bias:", (unsigned long)(dt->shared->u.atomic.u.f.ebias));

            fprintf(stream, "%*s%-*s %lu\n", indent, "", fwidth,
                    "Exponent size:", (unsigned long)(dt->shared->u.atomic.u.f.esize));

            fprintf(stream, "%*s%-*s %lu\n", indent, "", fwidth,
                    "Mantissa location:", (unsigned long)(dt->shared->u.atomic.u.f.mpos));

            fprintf(stream, "%*s%-*s %lu\n", indent, "", fwidth,
                    "Mantissa size:", (unsigned long)(dt->shared->u.atomic.u.f.msize));

        } /* end if */
        else if (H5T_INTEGER == dt->shared->type) {
            switch (dt->shared->u.atomic.u.i.sign) {
                case H5T_SGN_NONE:
                    s = "none";
                    break;

                case H5T_SGN_2:
                    s = "2's comp";
                    break;

                case H5T_SGN_ERROR:
                case H5T_NSGN:
                default:
                    snprintf(buf, sizeof(buf), "H5T_SGN_%d", (int)(dt->shared->u.atomic.u.i.sign));
                    s = buf;
                    break;
            } /* end switch */
            fprintf(stream, "%*s%-*s %s\n", indent, "", fwidth, "Sign scheme:", s);
        } /* end else if */
    }     /* end else */

    FUNC_LEAVE_NOAPI(SUCCEED)
} /* end H5O__dtype_debug() */

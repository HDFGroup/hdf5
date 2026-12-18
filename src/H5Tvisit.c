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
 * Module Info: This module contains most of the "core" functionality of
 *      the H5T interface, including the API initialization code, etc.
 *      Many routines that are infrequently used, or are specialized for
 *      one particular datatype class are in another module.
 */

/*-------------------------------------------------------------------------
 *
 * Created:		H5Tvisit.c
 *
 * Purpose:		Visit all the components of a datatype
 *
 *-------------------------------------------------------------------------
 */

/****************/
/* Module Setup */
/****************/

#include "H5Tmodule.h" /* This source code file is part of the H5T module */

/***********/
/* Headers */
/***********/
#include "H5private.h"   /* Generic Functions			*/
#include "H5Eprivate.h"  /* Error handling		  	*/
#include "H5MMprivate.h" /* Memory management			*/
#include "H5Tpkg.h"      /* Datatypes         			*/

/****************/
/* Local Macros */
/****************/

/******************/
/* Local Typedefs */
/******************/

/* Number of traversal frames kept on the C stack before spilling to the heap */
#define H5T_VISIT_INLINE_FRAMES 16

/* One composite datatype whose children are being visited */
typedef struct H5T_visit_frame_t {
    H5T_t   *dt;           /* Datatype being visited */
    unsigned next;         /* Next compound member to visit */
    bool     is_composite; /* Whether 'dt' is composite */
} H5T_visit_frame_t;

/********************/
/* Package Typedefs */
/********************/

/********************/
/* Local Prototypes */
/********************/

/*********************/
/* Package Variables */
/*********************/

/*****************************/
/* Library Private Variables */
/*****************************/

/*******************/
/* Local Variables */
/*******************/

/*-------------------------------------------------------------------------
 * Function:    H5T__visit
 *
 * Purpose:     Visit a datatype and all it's members and/or parents, making
 *              a callback for each.
 *
 * Return:	Non-negative on success/Negative on failure
 *
 *-------------------------------------------------------------------------
 */
herr_t
H5T__visit(H5T_t *dt, unsigned visit_flags, H5T_operator_t op, void *op_value)
{
    H5T_visit_frame_t  inline_stack[H5T_VISIT_INLINE_FRAMES]; /* Frames kept on the C stack */
    H5T_visit_frame_t *stack     = inline_stack;              /* Active frame stack */
    size_t             nalloc    = H5T_VISIT_INLINE_FRAMES;   /* Frames available in 'stack' */
    size_t             nframes   = 0;                         /* Frames in use */
    H5T_t             *cur       = dt;                        /* Datatype to enter next */
    herr_t             ret_value = SUCCEED;                   /* Return value */

    FUNC_ENTER_PACKAGE

    /* Sanity check */
    assert(dt);
    assert(op);

    while (cur || nframes > 0) {
        if (cur) {
            /* Enter a datatype */
            H5T_t *child        = NULL; /* First child to visit, if any */
            bool   is_composite = H5T_IS_COMPOSITE(cur->shared->type);

            /* If the callback is to be made on the datatype first, do that */
            if (is_composite && (visit_flags & H5T_VISIT_COMPOSITE_FIRST))
                if (op(cur, op_value) < 0)
                    HGOTO_ERROR(H5E_DATATYPE, H5E_BADITER, FAIL, "operator callback failed");

            switch (cur->shared->type) {
                case H5T_COMPOUND:
                    /* Members are visited from the frame */
                    break;

                case H5T_ARRAY:
                case H5T_VLEN:
                case H5T_ENUM:
                case H5T_COMPLEX:
                    child = cur->shared->parent;
                    break;

                case H5T_NO_CLASS:
                case H5T_NCLASSES:
                    /* Not real values */
                    HGOTO_ERROR(H5E_ARGS, H5E_UNSUPPORTED, FAIL, "operation not defined for datatype class");
                    break;

                case H5T_INTEGER:
                case H5T_FLOAT:
                case H5T_TIME:
                case H5T_STRING:
                case H5T_BITFIELD:
                case H5T_OPAQUE:
                case H5T_REFERENCE:
                default:
                    /* Visit "simple" datatypes here */
                    if (visit_flags & H5T_VISIT_SIMPLE)
                        if (op(cur, op_value) < 0)
                            HGOTO_ERROR(H5E_DATATYPE, H5E_BADITER, FAIL, "operator callback failed");
                    break;
            } /* end switch */

            if (H5T_COMPOUND == cur->shared->type || child) {
                /* Make room for one more frame, spilling to the heap if the inline frames run out */
                if (nframes == nalloc) {
                    H5T_visit_frame_t *new_stack;

                    if (nalloc > SIZE_MAX / (2 * sizeof(H5T_visit_frame_t)))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_OVERFLOW, FAIL, "datatype visit stack too large");

                    if (stack == inline_stack) {
                        if (NULL == (new_stack = (H5T_visit_frame_t *)H5MM_malloc(2 * nalloc *
                                                                                  sizeof(H5T_visit_frame_t))))
                            HGOTO_ERROR(H5E_DATATYPE, H5E_CANTALLOC, FAIL,
                                        "memory allocation failed for datatype visit stack");
                        memcpy(new_stack, inline_stack, nframes * sizeof(H5T_visit_frame_t));
                    }
                    else if (NULL == (new_stack = (H5T_visit_frame_t *)H5MM_realloc(
                                          stack, 2 * nalloc * sizeof(H5T_visit_frame_t))))
                        HGOTO_ERROR(H5E_DATATYPE, H5E_CANTALLOC, FAIL,
                                    "memory allocation failed for datatype visit stack");
                    stack = new_stack;
                    nalloc *= 2;
                }
                stack[nframes].dt           = cur;
                stack[nframes].next         = 0;
                stack[nframes].is_composite = is_composite;
                nframes++;
            }
            else if (is_composite && (visit_flags & H5T_VISIT_COMPOSITE_LAST)) {
                /* Composite without children to visit (a reference): it is already complete */
                if (op(cur, op_value) < 0)
                    HGOTO_ERROR(H5E_DATATYPE, H5E_BADITER, FAIL, "operator callback failed");
            }

            cur = child;
        }
        else {
            /* Resume the datatype on top of the stack */
            H5T_visit_frame_t *f = &stack[nframes - 1];

            if (H5T_COMPOUND == f->dt->shared->type && f->next < f->dt->shared->u.compnd.nmembs) {
                cur = f->dt->shared->u.compnd.memb[f->next++].type;
            }
            else {
                /* All children done: make the "last" callback and pop */
                H5T_t *done_dt = f->dt;

                nframes--;
                if (f->is_composite && (visit_flags & H5T_VISIT_COMPOSITE_LAST))
                    if (op(done_dt, op_value) < 0)
                        HGOTO_ERROR(H5E_DATATYPE, H5E_BADITER, FAIL, "operator callback failed");
            }
        }
    } /* end while */

done:
    if (stack != inline_stack)
        H5MM_xfree(stack);

    FUNC_LEAVE_NOAPI(ret_value)
} /* end H5T__visit() */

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
 * This file contains public declarations for the H5Z (data filter) developer
 *      support routines.
 */

#ifndef H5Zdevelop_H
#define H5Zdevelop_H

/* Include package's public header */
#include "H5Zpublic.h"

/*****************/
/* Public Macros */
/*****************/

/**
 * Version of the H5Z_class_t struct used in conjunction with H5Z_class4_t.
 *
 * The value is not 4.  A library that does not know a version number takes it
 * for the filter ID of an H5Z_class1_t, whose first member is the ID.  With
 * the value 4, HDF5 2.3 would replace its szip filter with the plugin.  The
 * value must be below #H5Z_FILTER_RESERVED and must never be used as a filter
 * ID.
 * \since 3.0.0
 */
#define H5Z_CLASS_T_VERS_4 (104)
/**
 * Version of the H5Z_class_t struct used in conjunction with H5Z_class3_t,
 * introduced in 2.3.0.
 */
#define H5Z_CLASS_T_VERS_3 (3)
/**
 * Previous version of the H5Z_class_t struct, used in conjunction with
 * H5Z_class2_t, introduced in 1.8.0. This macro was introduced in 2.3.0,
 * previously only #H5Z_CLASS_T_VERS was used.
 */
#define H5Z_CLASS_T_VERS_2 (2)
/**
 * Previous version of the H5Z_class_t struct, used in conjunction with
 * H5Z_class2_t, introduced in 1.8.0. This has the same effect as
 * #H5Z_CLASS_T_VERS_2, even though it has a different value. Retained for
 * compatibility with older versions of the library.
 */
#define H5Z_CLASS_T_VERS (1)

/* Define filter features that can be enabled on a per-filter basis */
/* These are specified in the 'feature_flags' field in H5Z_class3_t and H5Z_class4_t */
/**
 * Defining the H5Z_FEAT_FILTER_THREADSAFE for a filter means that the \p filter
 * callback is thread-safe and can be executed concurrently with multiple
 * threads.
 * \since 2.3.0
 */
#define H5Z_FEAT_FILTER_THREADSAFE 0x0000000000000001
/**
 * Defining the H5Z_FEAT_FILTER_NO_H5_CALLS for a filter means that the
 * \p filter callback does not make any HDF5 calls, excluding #H5OPEN,
 * H5allocate_memory(), H5resize_memory(), H5free_memory(), and all H5E
 * functions.
 * \since 2.3.0
 */
#define H5Z_FEAT_FILTER_NO_H5_CALLS 0x0000000000000002
/**
 * Defining the H5Z_FEAT_FILTER_CONFIG for an H5Z_class4_t filter means that
 * the \p filter callback reads its configuration string at execution time,
 * through H5Zctx_get_config(), instead of (or in addition to) \p cd_values.
 * Such a filter may leave \c set_config NULL: the library then checks only
 * the string's syntax.  Its pipeline entries store the string in a critical
 * block, and raw \p cd_values edits of those entries are rejected.  Ignored
 * for H5Z_class3_t.  For now this flag cannot be combined with
 * #H5Z_FEAT_FILTER_NO_H5_CALLS, because the H5Zconfig_*() accessors are
 * HDF5 calls.
 * \since 3.0.0
 */
#define H5Z_FEAT_FILTER_CONFIG 0x0000000000000004

/**
 * Maximum length of a filter class's \c name, not counting the NUL.  Enforced
 * for \c H5Z_class4_t. \since 3.0.0
 */
#define H5Z_FILTER_NAME_MAX_LEN 255u

/*******************/
/* Public Typedefs */
/*******************/

/**
 * Structure for filter callback property
 */
typedef struct H5Z_cb_t {
    H5Z_filter_func_t func;
    void             *op_data;
} H5Z_cb_t;

/**
 * \brief This callback determines if a filter can be applied to the dataset
 *        with the characteristics provided
 *
 * \dcpl_id
 * \type_id
 * \space_id
 *
 * \return \htri_t
 *
 * \details Before a dataset gets created, the \ref H5Z_can_apply_func_t
 *          callbacks for any filters used in the dataset creation property list
 *          are called with the dataset's dataset creation property list, the
 *          dataset's datatype and a dataspace describing a chunk (for chunked
 *          dataset storage).
 *
 *          The \ref H5Z_can_apply_func_t callback must determine if the
 *          combination of the dataset creation property list setting, the
 *          datatype and the dataspace represent a valid combination to apply
 *          this filter to.  For example, some cases of invalid combinations may
 *          involve the filter not operating correctly on certain datatypes (or
 *          certain datatype sizes), or certain sizes of the chunk dataspace.
 *
 *          The \ref H5Z_can_apply_func_t callback can be the NULL pointer, in
 *          which case, the library will assume that it can apply to any
 *          combination of dataset creation property list values, datatypes and
 *          dataspaces.
 *
 *          The \ref H5Z_can_apply_func_t callback returns positive a valid
 *          combination, zero for an invalid combination and negative for an
 *          error.
 */
//! <!-- [H5Z_can_apply_func_t_snip] -->
typedef htri_t (*H5Z_can_apply_func_t)(hid_t dcpl_id, hid_t type_id, hid_t space_id);
//! <!-- [H5Z_can_apply_func_t_snip] -->

/**
 * \brief The filter operation callback function, defining a filter's operation
 *        on data
 *
 * \dcpl_id
 * \type_id
 * \space_id
 *
 * \return \herr_t
 *
 * \details After the \ref H5Z_can_apply_func_t callbacks are checked for new
 *          datasets, the \ref H5Z_set_local_func_t callbacks for any filters
 *          used in the dataset creation property list are called. These
 *          callbacks receive the dataset's private copy of the dataset creation
 *          property list passed in to H5Dcreate() (i.e. not the actual property
 *          list passed in to H5Dcreate()) and the datatype ID passed in to
 *          H5Dcreate() (which is not copied and should not be modified) and a
 *          dataspace describing the chunk (for chunked dataset storage) (which
 *          should also not be modified).
 *
 *          The \ref H5Z_set_local_func_t callback must set any parameters that
 *          are specific to this dataset, based on the combination of the
 *          dataset creation property list values, the datatype and the
 *          dataspace. For example, some filters perform different actions based
 *          on different datatypes (or datatype sizes) or different number of
 *          dimensions or dataspace sizes.
 *
 *          The \ref H5Z_set_local_func_t callback can be the NULL pointer, in
 *          which case, the library will assume that there are no
 *          dataset-specific settings for this filter.
 *
 *          The \ref H5Z_set_local_func_t callback must return non-negative on
 *          success and negative for an error.
 */
//! <!-- [H5Z_set_local_func_t_snip] -->
typedef herr_t (*H5Z_set_local_func_t)(hid_t dcpl_id, hid_t type_id, hid_t space_id);
//! <!-- [H5Z_set_local_func_t_snip] -->

/**
 * \brief The filter operation callback function, defining a filter's operation
 *        on data
 *
 * \param[in] flags Bit vector specifying certain general properties of the filter
 * \param[in] cd_nelmts Number of elements in \p cd_values
 * \param[in] cd_values Auxiliary data for the filter
 * \param[in] nbytes The number of valid bytes in \p buf to be filtered
 * \param[in,out] buf_size The size of \p buf
 * \param[in,out] buf The filter buffer
 *
 * \return Returns the number of valid bytes of data contained in \p buf. In the
 *         case of failure, the return value is 0 (zero) and all pointer
 *         arguments are left unchanged.
 *
 * \details A filter gets definition flags and invocation flags (defined
 *          above), the client data array and size defined when the filter was
 *          added to the pipeline, the size in bytes of the data on which to
 *          operate, and pointers to a buffer and its allocated size.
 *
 *          The filter should store the result in the supplied buffer if
 *          possible, otherwise it can allocate a new buffer, freeing the
 *          original. The allocated size of the new buffer should be returned
 *          through the \p buf_size pointer and the new buffer through the \p
 *          buf pointer.
 *
 *          The return value from the filter is the number of bytes in the
 *          output buffer. If an error occurs then the function should return
 *          zero and leave all pointer arguments unchanged.
 *
 *          If this filter function is registered with an H5Z_class3_t whose
 *          feature flags include #H5Z_FEAT_FILTER_THREADSAFE, then the library
 *          may execute it concurrently from multiple threads, with separate,
 *          disjoint buffers. Internal threading is currently only used if every
 *          filter in the pipeline sets #H5Z_FEAT_FILTER_NO_H5_CALLS.
 *
 * \since 1.0.0
 *
 */
//! <!-- [H5Z_func_t_snip] -->
typedef size_t (*H5Z_func_t)(unsigned int flags, size_t cd_nelmts, const unsigned int cd_values[],
                             size_t nbytes, size_t *buf_size, void **buf);
//! <!-- [H5Z_func_t_snip] -->

/**
 * Opaque handle to a parsed filter parameter string.  The library parses the
 * string once and passes the handle to a filter's set_config callback; read
 * it with the H5Zconfig_*() functions.  That handle is owned by the library
 * and is valid only for the duration of the callback.  H5Zconfig_parse()
 * creates one outside a callback.  Keys passed to the H5Zconfig_*()
 * functions may be at most #H5Z_CONFIG_MAX_KEY_PATH bytes long, not counting
 * the NUL terminator.
 *
 * \since 3.0.0
 */
typedef struct H5Z_config_t H5Z_config_t;

/**
 * Opaque per-pipeline-entry context passed to an H5Z_class4_t filter
 * callback.  The library always passes a non-NULL context, valid only for
 * the duration of the call.  Read it with the H5Zctx_*() functions.
 *
 * \since 3.0.0
 */
typedef struct H5Z_filter_ctx_t H5Z_filter_ctx_t;

/**
 * \brief Callback to configure a filter from a key=value parameter string.
 *
 * \param[in]     config         Parsed parameter string, owned by the library
 * \param[in,out] flags          Filter flags (#H5Z_FLAG_MANDATORY or #H5Z_FLAG_OPTIONAL);
 *                               the callback may change them.
 * \param[in,out] cd_nelmts      Number of \p cd_values elements; see below.  Never NULL.
 * \param[out]    cd_values      Array to populate, or NULL for the size query.
 * \param[in]     cd_values_size Capacity of \p cd_values in elements; 0 for the size query.
 *
 * \return Non-negative on success; negative on failure.
 *
 * \details The library calls \c set_config twice for each parameter string,
 *          with the same \p config:
 *          -# <b>Size query.</b>  \p cd_values is NULL, \p cd_values_size is
 *             0 and \p *cd_nelmts is 0.  Validate \p config and set
 *             \p *cd_nelmts to the number of \p cd_values elements the filter
 *             needs, at most \c H5Z_MAX_CD_NELMTS.
 *          -# <b>Populate.</b>  \p cd_values has room for \p cd_values_size
 *             elements, at least the count from the size query, and
 *             \p *cd_nelmts holds that count.  Fill \p cd_values and leave
 *             \p *cd_nelmts unchanged; a different value is an error.
 *
 *          \p flags is the same variable in both calls, so a change made in
 *          the size query is visible in the populate call.  Returning
 *          negative from either call fails the \c H5Pappend_filter call that
 *          supplied the string; push an HDF5 error describing the bad
 *          parameter first.
 *
 *          The H5Zconfig_*() accessors may be called from this callback.
 *          \p config is valid only until the callback returns; do not close
 *          or keep it.
 *
 * \since 3.0.0
 */
typedef herr_t (*H5Z_set_config_func_t)(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts,
                                        unsigned cd_values[], size_t cd_values_size);

/**
 * \brief Callback to reconstruct a human-readable parameter string from cd_values.
 *
 * \param[in]  flags      Definition flags stored in the pipeline.
 * \param[in]  cd_nelmts  Number of elements in cd_values.
 * \param[in]  cd_values  Client data values.
 * \param[out] buf        Buffer to receive the parameter string, or NULL for size query.
 * \param[in,out] buf_size On entry, capacity of \p buf in bytes including the NUL, so
 *                        <tt>snprintf(buf, *buf_size, ...)</tt> works directly.  On return,
 *                        the string length excluding the NUL; with \p buf NULL, only this
 *                        is set.
 *
 * \return Non-negative on success; negative on failure.
 *
 * \details Used only when no parameter string is stored for the filter, e.g.
 *          one added with cd_values or read from a file.
 *
 * \note Format \c float and \c double values with \c \%.16e: 17 significant
 *       digits round-trip every double, and the exponent makes TOML read the
 *       value as a float.  Do not use \c \%a (not valid TOML) or plain
 *       \c \%g ("8.0" becomes the integer "8").
 *
 * \since 3.0.0
 */
typedef herr_t (*H5Z_get_config_func_t)(unsigned flags, size_t cd_nelmts, const unsigned cd_values[],
                                        char *buf, size_t *buf_size);

/**
 * \brief Extended filter callback type for H5Z_class4_t.
 *
 * Like \c H5Z_func_t, plus the pipeline entry's context \p ctx, the data
 * transfer property list \p dxpl_id and the chunk's scaled coordinates: an
 * array \p scaled of \p ndims elements.  \p ctx is never NULL; a filter that sets
 * #H5Z_FEAT_FILTER_CONFIG reads its configuration with H5Zctx_get_config().  \p scaled is
 * NULL and \p ndims is 0 for data with no chunk position, such as a fractal
 * heap block, or the fill-value chunk that the library filters once and
 * writes to every chunk it allocates early; such a chunk is later decoded
 * with its real coordinates, so a filter whose output depends on the
 * position must still be able to decode what it encoded with \p scaled NULL.
 *
 * \p dxpl_id is the transfer property list of the operation that runs the
 * filter.  Chunks written through the chunk cache are filtered when they
 * are flushed, which may happen during a later call (another H5Dwrite(),
 * H5Dclose(), H5Fflush() or H5Fclose()), so the list may not be the one
 * passed to the H5Dwrite() that wrote the data.  This matches the other
 * transfer properties that affect filters, such as H5Pset_edc_check() and
 * H5Pset_filter_callback().  Keep per-dataset settings in \p cd_values.
 * The library or the application owns \p dxpl_id: the callback may query it,
 * but must not modify or close it, or keep it after returning.
 *
 * As for \c H5Z_func_t, the \c H5Z_FEAT_* flags in the class's
 * \c feature_flags tell the library whether the callback may run concurrently
 * in several threads.  Querying \p dxpl_id is an HDF5 call, so a filter that
 * sets #H5Z_FEAT_FILTER_NO_H5_CALLS must not use it.
 *
 * \since 3.0.0
 */
typedef size_t (*H5Z_func2_t)(unsigned int flags, size_t cd_nelmts, const unsigned int cd_values[],
                              const H5Z_filter_ctx_t *ctx, hid_t dxpl_id, size_t ndims, const hsize_t *scaled,
                              size_t nbytes, size_t *buf_size, void **buf);

/**
 * \brief Version 4 filter class structure with optional string-configuration callbacks.
 *
 * The first nine members line up with \c H5Z_class3_t, but \c filter has
 * the \c H5Z_func2_t signature: an \c H5Z_func_t cannot be reused.
 * \c feature_flags takes the same \c H5Z_FEAT_* flags as in \c H5Z_class3_t.
 *
 * \since 3.0.0
 */
//! <!-- [H5Z_class4_t_snip] -->
typedef struct H5Z_class4_t {
    int                   version;         /**< Set to #H5Z_CLASS_T_VERS_4                 */
    H5Z_filter_t          id;              /**< Filter ID number                           */
    unsigned              encoder_present; /**< Does this filter have an encoder?          */
    unsigned              decoder_present; /**< Does this filter have a decoder?           */
    const char           *name;            /**< Unique identifier, e.g. "zfp"; required    */
    H5Z_can_apply_func_t  can_apply;       /**< The "can apply" callback for a filter      */
    H5Z_set_local_func_t  set_local;       /**< The "set local" callback for a filter      */
    H5Z_func2_t           filter;          /**< The actual filter function                 */
    uint64_t              feature_flags;   /**< Feature flags (H5Z_FEAT_*)                 */
    H5Z_set_config_func_t set_config;      /**< String configuration callback; may be NULL */
    H5Z_get_config_func_t get_config;      /**< Parameter string reconstruction; may be NULL */
    const char           *description;     /**< Human-readable description; may be NULL */
} H5Z_class4_t;
//! <!-- [H5Z_class4_t_snip] -->

/**
 * The filter table maps filter identification numbers to structs that
 * contain a pointers to the filter function and timing statistics.
 */
//! <!-- [H5Z_class3_t_snip] -->
typedef struct H5Z_class3_t {
    int                  version;         /**< Version number of the H5Z_class_t struct     */
    H5Z_filter_t         id;              /**< Filter ID number                             */
    unsigned             encoder_present; /**< Does this filter have an encoder?            */
    unsigned             decoder_present; /**< Does this filter have a decoder?             */
    const char          *name;            /**< Comment for debugging                        */
    H5Z_can_apply_func_t can_apply;       /**< The "can apply" callback for a filter        */
    H5Z_set_local_func_t set_local;       /**< The "set local" callback for a filter        */
    H5Z_func_t           filter;          /**< The actual filter function                   */
    uint64_t             feature_flags;   /**< Feature flags                                */
} H5Z_class3_t;
//! <!-- [H5Z_class3_t_snip] -->

/**
 * The filter table maps filter identification numbers to structs that
 * contain a pointers to the filter function and timing statistics.
 */
//! <!-- [H5Z_class2_t_snip] -->
typedef struct H5Z_class2_t {
    int                  version;         /**< Version number of the H5Z_class_t struct     */
    H5Z_filter_t         id;              /**< Filter ID number                             */
    unsigned             encoder_present; /**< Does this filter have an encoder?            */
    unsigned             decoder_present; /**< Does this filter have a decoder?             */
    const char          *name;            /**< Comment for debugging                        */
    H5Z_can_apply_func_t can_apply;       /**< The "can apply" callback for a filter        */
    H5Z_set_local_func_t set_local;       /**< The "set local" callback for a filter        */
    H5Z_func_t           filter;          /**< The actual filter function                   */
} H5Z_class2_t;
//! <!-- [H5Z_class2_t_snip] -->

/********************/
/* Public Variables */
/********************/

/*********************/
/* Public Prototypes */
/*********************/

#ifdef __cplusplus
extern "C" {
#endif

/**
 * \ingroup H5Z
 *
 * \brief Parses a filter parameter string
 *
 * \param[in] params  TOML key=value parameter string, with or without outer
 *                    braces; NULL or "" gives a config with no keys
 *
 * \return Parsed config, or NULL on failure
 *
 * \details Filters receive an already-parsed config in their set_config
 *          callback and do not need this function.  It is for code that
 *          reads a parameter string outside a callback, such as a test that
 *          checks a filter's get_config output.  Free the result with
 *          H5Zconfig_close().
 *
 *          \p params is the body of a TOML v1.0.0 inline table, such as
 *          "level = 6, mode = \"fast\"".  Integers, floats, booleans and
 *          strings can be read with the H5Zconfig_get_*() functions; arrays
 *          and dates parse but have no accessor.  Float literals use '.' as the
 *          decimal separator whatever the application's LC_NUMERIC locale.
 *          Parsing fails if:
 *          - the string is not valid TOML (including invalid UTF-8), or its
 *            outer braces are unbalanced or doubled;
 *          - it uses syntax that TOML v1.1 added: comments, newlines or a
 *            trailing comma in a table, hexadecimal or ESC string escapes
 *            (<tt>\\x</tt>, <tt>\\e</tt>), or times without seconds;
 *          - it nests arrays or tables about 30 levels deep or more;
 *          - it is longer than #H5Z_CONFIG_STRING_MAX bytes, or has more
 *            than #H5Z_CONFIG_MAX_PARAMS leaf keys (keys in nested tables
 *            count individually; an array or empty table counts as one);
 *          - a quoted key is empty or contains '.' or NUL (use a nested table or dotted
 *            key instead), or a string value contains NUL.
 *
 * \since 3.0.0
 */
H5_DLL H5Z_config_t *H5Zconfig_parse(const char *params);

/**
 * \ingroup H5Z
 *
 * \brief Frees a config returned by H5Zconfig_parse()
 *
 * \param[in] config  Config to free, or NULL
 *
 * \return \herr_t
 *
 * \details Fails, without freeing anything, on the config passed to a
 *          set_config callback; the library owns that one.
 *
 * \since 3.0.0
 */
H5_DLL herr_t H5Zconfig_close(H5Z_config_t *config);

/**
 * \ingroup H5Z
 *
 * \brief Rejects keys a filter does not recognize
 *
 * \param[in] config      Parsed filter parameters
 * \param[in] known_keys  NULL-terminated list of accepted keys
 *
 * \return \herr_t
 *
 * \details Fails if \p config contains a key that is not in \p known_keys.
 *          Nested keys are matched by dotted path, so "a = {b = 1}" and
 *          "a.b = 1" both match "a.b".  An empty table, "a = {}", is
 *          matched as "a".  An array is matched by its own key; keys of
 *          tables inside it are not checked.  Paths longer than #H5Z_CONFIG_MAX_KEY_PATH
 *          bytes are rejected.
 *
 * \since 3.0.0
 */
H5_DLL herr_t H5Zconfig_validate_keys(const H5Z_config_t *config, const char *const known_keys[]);

/**
 * \ingroup H5Z
 *
 * \brief Checks whether a key is present in parsed filter parameters
 *
 * \param[in] config  Parsed filter parameters
 * \param[in] key     Key to search for (case-sensitive; a dotted path is allowed)
 *
 * \return Positive if the key is present, 0 if absent, negative on error.
 *
 * \since 3.0.0
 */
H5_DLL htri_t H5Zconfig_has_key(const H5Z_config_t *config, const char *key);

/**
 * \ingroup H5Z
 *
 * \brief Looks up a TOML integer value in parsed filter parameters
 *
 * \param[in]  config  Parsed filter parameters
 * \param[in]  key     Key to search for (case-sensitive; a dotted path is allowed)
 * \param[out] out     Receives the value
 *
 * \return Positive if found, 0 if not found, negative on error.
 *
 * \details Accepts decimal integers with an optional sign, and unsigned
 *          0x (hex), 0o (octal) and 0b (binary) integers, all with optional
 *          underscore digit separators.  Returns
 *          negative (H5E_BADVALUE) if the value is not a TOML integer.
 *
 * \since 3.0.0
 */
H5_DLL htri_t H5Zconfig_get_int(const H5Z_config_t *config, const char *key, int64_t *out);

/**
 * \ingroup H5Z
 *
 * \brief Looks up a TOML float value in parsed filter parameters
 *
 * \param[in]  config  Parsed filter parameters
 * \param[in]  key     Key to search for (case-sensitive; a dotted path is allowed)
 * \param[out] out     Receives the value
 *
 * \return Positive if found, 0 if not found, negative on error.
 *
 * \details Also accepts a TOML integer, so "rate = 8" and "rate = 8.0" are
 *          equivalent, if its magnitude is at most 2^53 (the range in which
 *          a double holds every integer exactly).  Returns negative
 *          (H5E_BADVALUE) for a larger integer, any other type, inf or nan.
 *
 * \since 3.0.0
 */
H5_DLL htri_t H5Zconfig_get_double(const H5Z_config_t *config, const char *key, double *out);

/**
 * \ingroup H5Z
 *
 * \brief Looks up a TOML boolean value in parsed filter parameters
 *
 * \param[in]  config  Parsed filter parameters
 * \param[in]  key     Key to search for (case-sensitive; a dotted path is allowed)
 * \param[out] out     Receives the value
 *
 * \return Positive if found, 0 if not found, negative on error.
 *
 * \details Accepts "true" or "false" (lowercase, per TOML).  Returns negative
 *          if the value is not a TOML boolean.
 *
 * \since 3.0.0
 */
H5_DLL htri_t H5Zconfig_get_bool(const H5Z_config_t *config, const char *key, bool *out);

/**
 * \ingroup H5Z
 *
 * \brief Looks up a TOML string value in parsed filter parameters
 *
 * \param[in]     config    Parsed filter parameters
 * \param[in]     key       Key to search for (case-sensitive; a dotted path is allowed)
 * \param[out]    buf       Buffer for the unquoted string, or NULL for a size query
 * \param[in,out] buf_size  On entry, capacity of \p buf; on return, the string
 *                          length excluding the NUL.  Must not be NULL.
 *
 * \return Positive if found, 0 if not found, negative on error.
 *
 * \details Returns negative (H5E_BADVALUE) if the value is not a TOML string.
 *          If \p buf is too small, returns negative and pushes H5E_OVERFLOW;
 *          \p buf_size still receives the length and \p buf is unchanged.
 *
 * \since 3.0.0
 */
H5_DLL htri_t H5Zconfig_get_str(const H5Z_config_t *config, const char *key, char *buf, size_t *buf_size);

/**
 * \ingroup H5Z
 *
 * \brief Returns the configuration a filter callback runs with
 *
 * \param[in] ctx  Context passed to an #H5Z_func2_t filter callback
 *
 * \return Parsed configuration, or NULL
 *
 * \details For a filter class that sets #H5Z_FEAT_FILTER_CONFIG, returns the
 *          parsed configuration string of the pipeline entry the callback
 *          is running for; read it with the H5Zconfig_*() functions.
 *          Returns NULL for a filter without that flag, or for an entry
 *          appended without a string (for example with H5Pset_filter()),
 *          in which case the filter uses its defaults.  The library owns
 *          the configuration; it is valid only until the callback returns.
 *
 *          This function takes no lock and pushes no error.
 *
 * \since 3.0.0
 */
H5_DLL const H5Z_config_t *H5Zctx_get_config(const H5Z_filter_ctx_t *ctx);

/**
 * \ingroup H5Z
 *
 * \brief Registers a new filter with the HDF5 library
 *
 * \param[in] cls A pointer to a buffer for the struct containing the
 *                filter-definition
 *
 * \return \herr_t
 *
 * \details H5Zregister() registers a new filter with the HDF5 library.
 *
 * \details Making a new filter available to an application is a two-step
 *          process. The first step is to write the three filter callback
 *          functions described below: \c can_apply, \c set_local, and \c
 *          filter. This call to H5Zregister(), registering the filter with the
 *          library, is the second step. The can_apply and set_local fields can
 *          be set to NULL if they are not required for the filter being
 *          registered.
 *
 *          H5Zregister() accepts a single parameter, a pointer to a buffer for
 *          the \p cls data structure. That data structure must conform to one
 *          of the following definitions:
 *          \snippet this H5Z_class1_t_snip
 *          ,
 *          \snippet this H5Z_class2_t_snip
 *          ,
 *          \snippet this H5Z_class3_t_snip
 *          , or, for filters that use the extended filter callback and the
 *          string-configuration callbacks (\c set_config / \c get_config),
 *          the newer #H5Z_class4_t:
 *          \snippet this H5Z_class4_t_snip
 *          For #H5Z_class4_t, \c version is #H5Z_CLASS_T_VERS_4 and \c name
 *          is required: at most #H5Z_FILTER_NAME_MAX_LEN bytes from
 *          <tt>[A-Za-z0-9_.-]</tt>, starting with a letter, and unique among
 *          #H5Z_class4_t filters.  The names of the library's filters
 *          ("deflate", "shuffle", "fletcher32", "szip", "nbit" and
 *          "scaleoffset") are reserved, even in builds without them.  The
 *          library copies \c name and \c description, so they need not
 *          outlive the call.  \c filter has the #H5Z_func2_t signature, and
 *          \c description, \c set_config and \c get_config may be NULL.
 *          The \c name description below applies to #H5Z_class1_t,
 *          #H5Z_class2_t and #H5Z_class3_t.
 *
 *          \c version is a library-defined value reporting the version number
 *          of the #H5Z_class_t struct. This must be set to #H5Z_CLASS_T_VERS_4
 *          if using #H5Z_class4_t, #H5Z_CLASS_T_VERS_3 if using #H5Z_class3_t,
 *          or #H5Z_CLASS_T_VERS_2 or #H5Z_CLASS_T_VERS if using #H5Z_class2_t.
 *
 *          \c id is the identifier for the new filter. This is a user-defined
 *          value between #H5Z_FILTER_RESERVED and #H5Z_FILTER_MAX. These
 *          values are defined in the HDF5 source file H5Zpublic.h, but the
 *          symbols #H5Z_FILTER_RESERVED and #H5Z_FILTER_MAX should always be
 *          used instead of the literal values.
 *
 *          \c encoder_present is a library-defined value indicating whether
 *          the filter's encoding capability is available to the application.
 *
 *          \c decoder_present is a library-defined value indicating whether
 *          the filter's encoding capability is available to the application.
 *
 *          \c name is a descriptive comment used for debugging, may contain a
 *          descriptive name for the filter, and may be the null pointer.
 *
 *          \c can_apply, described in detail below, is a user-defined callback
 *          function that determines whether the combination of the dataset
 *          creation property list values, the datatype, and the dataspace
 *          represent a valid combination to apply this filter to.
 *
 *          \c set_local, described in detail below, is a user-defined callback
 *          function that sets any parameters that are specific to this
 *          dataset, based on the combination of the dataset creation property
 *          list values, the datatype, and the dataspace.
 *
 *          \c filter, described in detail below, is a user-defined callback
 *          function which performs the action of the filter.
 *
 *          \c feature_flags is a bit-flags type parameter indicating features
 *          this filter supports. Available flags are:
 *          \li #H5Z_FEAT_FILTER_THREADSAFE : This should be set if the
 *          \p filter callback is thread-safe with respect to its own internal
 *          structures.
 *          \li #H5Z_FEAT_FILTER_NO_H5_CALLS : This should be set if the \p
 *          filter callback does not make any HDF5 library calls (except
 *          #H5OPEN, H5allocate_memory(), H5resize_memory(), H5free_memory(),
 *          and all H5Efunctions).
 *
 *          All other bits will be ignored. The filter should set all other bits
 *          to zero so they are not erroneously interpreted as features by a
 *          future version of the library.
 *
 *          The statistics associated with a filter are not reset by this
 *          function; they accumulate over the life of the library.
 *
 *          #H5Z_class_t is a macro that maps to either H5Z_class1_t,
 *          H5Z_class2_t, H5Z_class3_t, or H5Z_class4_t, depending on the needs
 *          of the application. To affect only this macro, H5Z_class_t_vers may
 *          be defined as either 1, 2, 3, or 4. Otherwise, it will behave in the same
 *          manner as other API compatibility macros. See \ref api-compat-macros
 *          for more information. H5Z_class1_t matches the #H5Z_class_t
 *          structure that is used in the 1.6.x versions of the HDF5 library,
 *          while H5Z_class2_t matches the #H5Z_class_t structure used in the
 *          1.8.x through 2.x.x versions of the library. H5Z_class3_t became
 *          available in 2.3.0 and is the default from 3.0.0. H5Z_class4_t,
 *          added in 3.0.0, is never the default: an application selects it
 *          by defining H5Z_class_t_vers to 4, or by declaring an H5Z_class4_t.
 *
 *          H5Zregister() will automatically detect which structure type has
 *          been passed in, regardless of the mapping of the #H5Z_class_t macro.
 *          However, the application must make sure that the fields are filled
 *          in according to the correct structure definition if the macro is
 *          used to declare the structure.
 *
 *          \Bold{The callback functions:}\n Before H5Zregister() can link a
 *          filter into an application, three callback functions must be
 *          defined as described in the HDF5 library header file H5Zpublic.h.
 *
 *          When a filter is applied to the fractal heap for a group (e.g.,
 *          when compressing group metadata) and if they can apply and set local
 *          callback functions that have been defined for that filter, HDF5 passes
 *          the value -1 for all parameters for those callback functions. This
 *          is done to ensure that the filter will not be applied to groups if
 *          it relies on these parameters, as they are not applicable to group
 *          fractal heaps; to operate on group fractal heaps, a filter must be
 *          capable of operating on an opaque block of binary data.
 *
 *          The \Emph{can-apply} callback function must return a positive value
 *          for a valid combination, zero for an invalid combination, and a
 *          negative value for an error.
 *          \snippet this H5Z_can_apply_func_t_snip
 *
 *          Before a dataset is created, the \Emph{can apply} callbacks for any
 *          filters used in the dataset creation property list are called with
 *          the dataset's dataset creation property list, \c dcpl_id, the
 *          dataset's datatype, \p type_id, and a dataspace describing a chunk,
 *          \p space_id, (for chunked dataset storage).
 *
 *          This callback must determine whether the combination of the dataset
 *          creation property list settings, the datatype, and the dataspace
 *          represent a valid combination to which to apply this filter. For
 *          example, an invalid combination may involve the filter not
 *          operating correctly on certain datatypes, on certain datatype
 *          sizes, or on certain sizes of the chunk dataspace. If this filter
 *          is enabled through H5Pset_filter() as optional and the can apply
 *          function returns 0, the library will skip the filter in the filter
 *          pipeline.
 *
 *          This callback can be the NULL pointer, in which case the library
 *          will assume that the filter can be applied to a dataset with any
 *          combination of dataset creation property list values, datatypes,
 *          and dataspaces.
 *
 *          The \Emph{set local} callback function is defined as follows:
 *          \snippet this H5Z_set_local_func_t_snip
 *
 *          After the can apply callbacks are checked for a new dataset, the
 *          \Emph{set local} callback functions for any filters used in the
 *          dataset creation property list are called. These callbacks receive
 *          \c dcpl_id, the dataset's private copy of the dataset creation
 *          property list passed into H5Dcreate() (i.e. not the actual
 *          property list passed into H5Dcreate()); \c type_id, the datatype
 *          identifier passed into H5Dcreate(), which is not copied and should
 *          not be modified; and \c space_id, a dataspace describing the chunk
 *          (for chunked dataset storage), which should also not be modified.
 *
 *          The set local callback must set any filter parameters that are
 *          specific to this dataset, based on the combination of the dataset
 *          creation property list values, the datatype, and the dataspace. For
 *          example, some filters perform different actions based on different
 *          datatypes, datatype sizes, numbers of dimensions, or dataspace
 *          sizes.
 *
 *          The \Emph{set local} callback may be the NULL pointer, in which
 *          case, the library will assume that there are no dataset-specific
 *          settings for this filter.
 *
 *          The \Emph{set local} callback function must return a non-negative
 *          value on success and a negative value for an error.
 *
 *          The \Emph{filter operation} callback function, defining the
 *          filter's operation on the data, is defined as follows:
 *          \snippet this H5Z_func_t_snip
 *
 *          The parameters \c flags, \c cd_nelmts, and \c cd_values are the
 *          same as for the function H5Pset_filter(). The one exception is that
 *          an additional flag, #H5Z_FLAG_REVERSE, is set when the filter is
 *          called as part of the input pipeline.
 *
 *          The parameter \c buf points to the input buffer which has a size of
 *          \c buf_size bytes, \c nbytes of which are valid data.
 *
 *          The filter should perform the transformation in place if possible.
 *          If the transformation cannot be done in place, then the filter
 *          should allocate a new buffer and assign it to \c buf, assigning
 *          the allocated size of that buffer to \c buf_size. The old
 *          buffer should be freed by the filter.
 *
 *          Some care must be taken with the functions that allocate and free
 *          memory. Standard C library functions like malloc(3) and free(3)
 *          will work in many cases, but if there is a mismatch between the
 *          memory allocators used in the library and any filter that
 *          reallocates a buffer, there could be problems. This is most often
 *          the case with Windows and/or when debugging memory allocators are being
 *          used. In both cases, the "state" of the memory allocator lies in
 *          different libraries and will get corrupted if you allocate in one
 *          library and free in another. Windows adds the C standard library
 *          via dlls that can vary with Visual Studio version and debug vs.
 *          release builds. Static links to the MSVC CRT can also introduce
 *          a new memory allocator state.
 *
 *          The library does provide H5allocate_memory() and H5free_memory()
 *          functions that will use the library's allocation and free functions,
 *          however using these functions will require linking your filter to
 *          a particular version of the library, which may be inconvenient.
 *
 *          If successful, the \Emph{filter operation} callback function
 *          returns the number of valid bytes of data contained in \c buf. The
 *          returned \c *buf_size must be large enough to hold the returned (via
 *          the return value) data size. In the case of failure, the return
 *          value is 0 (zero) and all pointer arguments are left unchanged.
 *
 *          When the filter is run in reverse mode, the \Emph{filter operation}
 *          callback function must return, if successful, a data size that is
 *          exactly equal to the original data size (\c nbytes) before the
 *          filter was run in forward mode.
 *
 *          If this \Emph{filter operation} callback function is registered with
 *          an H5Z_class3_t or H5Z_class4_t whose feature flags include
 *          #H5Z_FEAT_FILTER_THREADSAFE, then the library may execute it
 *          concurrently from multiple threads. Internal threading is currently
 *          only used if every filter in the pipeline sets
 *          #H5Z_FEAT_FILTER_NO_H5_CALLS.
 *
 * \version 3.0.0 Function now accepts a pointer to H5Z_class4_t.
 * \version 2.3.0 Function now accepts a pointer to H5Z_class3_t in addition
 *                to H5Z_class2_t and H5Z_class1_t.
 * \version 1.8.6 Return type for the \Emph{can apply} callback function,
 *                \ref H5Z_can_apply_func_t, changed to \ref htri_t.
 * \version 1.8.5 Semantics of the \Emph{can apply} and \Emph{set local}
 *                callback functions changed to accommodate the use of filters
 *                with group fractal heaps.
 * \version 1.8.3 #H5Z_class_t renamed to H5Z_class2_t, H5Z_class1_t structure
 *                introduced for backwards compatibility with release 1.6.x,
 *                and #H5Z_class_t macro introduced in this release. Function
 *                modified to accept either structure type.
 * \version 1.8.0 The fields \c version, \c encoder_present, and
 *                \c decoder_present were added to the #H5Z_class_t \c struct
 *                in this release.
 * \version 1.6.0 This function was substantially revised in Release 1.6.0 with
 *                a new #H5Z_class_t struct and new set local and can apply
 *                callback functions.
 *
 * \since 1.0.0
 *
 */
H5_DLL herr_t H5Zregister(const void *cls);
/**
 * \ingroup H5Z
 *
 * \brief Unregisters a filter.
 *
 * \param[in] id Identifier of the filter to be unregistered.
 * \return \herr_t
 *
 * \details H5Zunregister() unregisters the filter specified in \p id.
 *
 * \details This function first iterates through all opened datasets and
 *          groups. If an open object that uses this filter is found, the
 *          function will fail with a message indicating that an object using
 *          the filter is still open. All open files are then flushed to make
 *          sure that all cached data that may use this filter are written out.
 *
 *          If the application is a parallel program, all processes that
 *          participate in collective data writing should call this function to
 *          ensure that all data is flushed.
 *
 *          After a call to H5Zunregister(), the filter specified in filter
 *          will no longer be available to the application.
 *
 * \version 1.8.12 Function modified to check for open objects using the
 *                 filter.
 * \since 1.6.0
 */
H5_DLL herr_t H5Zunregister(H5Z_filter_t id);

#ifdef __cplusplus
}
#endif

/* Symbols defined for compatibility with previous versions of the HDF5 API.
 *
 * Use of these symbols is deprecated.
 */
#ifndef H5_NO_DEPRECATED_SYMBOLS

/**
 * The filter table maps filter identification numbers to structs that
 * contain a pointers to the filter function and timing statistics.
 */
//! <!-- [H5Z_class1_t_snip] -->
typedef struct H5Z_class1_t {
    H5Z_filter_t         id;        /**< Filter ID number			     */
    const char          *name;      /**< Comment for debugging		     */
    H5Z_can_apply_func_t can_apply; /**< The "can apply" callback for a filter */
    H5Z_set_local_func_t set_local; /**< The "set local" callback for a filter */
    H5Z_func_t           filter;    /**< The actual filter function		     */
} H5Z_class1_t;
//! <!-- [H5Z_class1_t_snip] -->

#endif /* H5_NO_DEPRECATED_SYMBOLS */

#endif /* H5Zdevelop_H */

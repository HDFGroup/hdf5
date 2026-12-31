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
 * Tests for the string-based filter configuration API:
 *   - H5Pappend_filter / H5Pmodify_filter_by_idx / H5Pget_filter_params_by_idx
 *   - Typed TOML accessor functions (H5Zconfig_get_int, _get_str, etc.)
 *   - Built-in filter set_config / get_config round-trips
 *   - The parsed-config handle, key validation, input limits and locale
 *   - H5Z_class4_t registration, filter names and H5Zget_filter_class_info
 *   - The H5Z_func2_t extended filter callback
 *   - Configuration strings in the filter pipeline message (version 3)
 */

#include "h5test.h"
#include "H5srcdir.h"

/*
 * This file needs to access private routines from the H5Z package.
 */
#define H5Z_FRIEND /*suppress error about including H5Zpkg      */
#include "H5Zpkg.h"

#include <locale.h>

static const char *FILENAME[] = {"tfilter2", "tfilter2_cfg", "tfilter2_cfg_copy", NULL};

/* Set by CFG_CALL, so that a test of an accessor error can check that the
 * string itself parsed */
static bool cfg_parsed = false;

/* Parse PARAMS, call an accessor on the result, and free it.  A NULL PARAMS
 * passes a NULL config so that the accessor's own argument check runs. */
#define CFG_CALL(params, call)                                                                               \
    do {                                                                                                     \
        H5Z_config_t *cfg_ = NULL;                                                                           \
        htri_t        r_   = FAIL;                                                                           \
                                                                                                             \
        cfg_parsed = false;                                                                                  \
        if ((params) && NULL == (cfg_ = H5Zconfig_parse(params)))                                            \
            return FAIL;                                                                                     \
        cfg_parsed = true;                                                                                   \
        r_         = (call);                                                                                 \
        H5Zconfig_close(cfg_);                                                                               \
        return r_;                                                                                           \
    } while (0)

static htri_t
cfg_has_key(const char *params, const char *key)
{
    CFG_CALL(params, H5Zconfig_has_key(cfg_, key));
}
static htri_t
cfg_get_int(const char *params, const char *key, int64_t *out)
{
    CFG_CALL(params, H5Zconfig_get_int(cfg_, key, out));
}
static htri_t
cfg_get_double(const char *params, const char *key, double *out)
{
    CFG_CALL(params, H5Zconfig_get_double(cfg_, key, out));
}
static htri_t
cfg_get_bool(const char *params, const char *key, bool *out)
{
    CFG_CALL(params, H5Zconfig_get_bool(cfg_, key, out));
}
static htri_t
cfg_get_str(const char *params, const char *key, char *buf, size_t *buf_size)
{
    CFG_CALL(params, H5Zconfig_get_str(cfg_, key, buf, buf_size));
}

/* Bit-for-bit double comparison; the accessors must round-trip exactly */
static bool
dbl_same(double a, double b)
{
    return memcmp(&a, &b, sizeof(double)) == 0;
}

/* -----------------------------------------------------------------------
 * Parser tests - typed TOML accessor functions
 * ---------------------------------------------------------------------- */
static int
test_parser(void)
{
    char    vbuf[256];
    size_t  vsz;
    int64_t ival;
    double  dval;
    bool    bval;
    htri_t  ret;

    TESTING("H5Zconfig_get_int: basic integer lookup");
    ret = cfg_get_int("level = 6, mode = 2", "level", &ival);
    if (ret <= 0 || ival != 6)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: key not found");
    ret = cfg_get_int("level = 6", "mode", &ival);
    if (ret != 0)
        TEST_ERROR;
    PASSED();

    /* RFC-HDFG-2026-001 parse-09: keys are case-sensitive */
    TESTING("H5Zconfig_get_int: key lookup is case-sensitive (LEVEL != level)");
    ret = cfg_get_int("LEVEL = 6", "level", &ival);
    if (ret != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_has_key: key present");
    ret = cfg_has_key("level = 6, compress = true", "compress");
    if (ret <= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_has_key: key absent");
    ret = cfg_has_key("level = 6", "mode");
    if (ret != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: double-quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("name = \"hello world\"", "name", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "hello world") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: single-quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("name = 'hello world'", "name", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "hello world") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_bool: boolean true");
    ret = cfg_get_bool("compress = true", "compress", &bval);
    if (ret <= 0 || !bval)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_bool: boolean false");
    ret = cfg_get_bool("compress = false", "compress", &bval);
    if (ret <= 0 || bval)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: float value");
    ret = cfg_get_double("tol = 1.5", "tol", &dval);
    if (ret <= 0 || !dbl_same(dval, 1.5))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: NULL config error");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int(NULL, "key", &ival);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: NULL key error");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("level = 6", NULL, &ival);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: duplicate key error");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("level = 6, level = 9", "level", &ival);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: whitespace around equals");
    ret = cfg_get_int("  level = 6 , mode = 2 ", "level", &ival);
    if (ret <= 0 || ival != 6)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: braced inline-table form");
    ret = cfg_get_int("{level = 6, mode = 2}", "level", &ival);
    if (ret <= 0 || ival != 6)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: braced inline-table form");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("{ coding = \"entropy\" }", "coding", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "entropy") != 0)
        TEST_ERROR;
    PASSED();

    /* "a = {b = ...}" and "a.b = ..." must resolve identically */
    TESTING("H5Zconfig_get_str: dotted-key into nested table (dotted form)");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("compressor.name = \"zlib\", shuffle = 1", "compressor.name", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "zlib") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: dotted-key into nested table (inline-table form)");
    ret = cfg_get_int("compressor = {name = \"zlib\", level = 6}", "compressor.level", &ival);
    if (ret <= 0 || ival != 6)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: top-level sibling alongside nested table");
    ret = cfg_get_int("compressor = {name = \"zlib\", level = 6}, shuffle = 1", "shuffle", &ival);
    if (ret <= 0 || ival != 1)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: missing dotted key returns 0");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("compressor.name = \"zlib\"", "compressor.missing", vbuf, &vsz);
    if (ret != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: type mismatch error (integer key)");
    H5E_BEGIN_TRY
    {
        vsz = sizeof(vbuf);
        ret = cfg_get_str("level = 6", "level", vbuf, &vsz);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: negative integer");
    ret = cfg_get_int("offset = -4", "offset", &ival);
    if (ret <= 0 || ival != -4)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: scientific notation");
    ret = cfg_get_double("tol = 1.0e-6", "tol", &dval);
    if (ret <= 0 || dval < 9.9e-7 || dval > 1.1e-6)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: comma inside quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("path = \"/data/run_1,v2/dict.bin\"", "path", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "/data/run_1,v2/dict.bin") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: backslash-quote escape in double-quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("msg = \"say \\\"hi\\\"\"", "msg", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "say \"hi\"") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_has_key: empty string is valid (no params)");
    ret = cfg_has_key("", "level");
    if (ret != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: inf rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_double("tol = inf", "tol", &dval);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: nan rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_double("tol = nan", "tol", &dval);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    /* Decimal literals that overflow or underflow a double (tomlc17 PR #50) */
    TESTING("H5Zconfig_get_double: literal overflowing to inf rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_double("tol = 1e400", "tol", &dval);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: literal underflowing to -0.0 rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_double("tol = -1e-400", "tol", &dval);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: semicolon outside quotes rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("level = 6; mode = 2", "level", &ival);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: underscore digit separator");
    ret = cfg_get_int("count = 1_000_000", "count", &ival);
    if (ret <= 0 || ival != 1000000)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: hex prefix 0x");
    ret = cfg_get_int("flags = 0xff", "flags", &ival);
    if (ret <= 0 || ival != 255)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: hex-float literal is rejected (not TOML)");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_double("rate = 0x1.8p+1", "rate", &dval);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_double: 17-digit decimal round-trips exactly");
    {
        const double origs[] = {0.1, 1.0 / 3.0, 3.0, -0.5, 6.02214076e23, 2.2250738585072014e-308};
        char         pstr[64];
        double       rt;
        size_t       i;

        for (i = 0; i < sizeof(origs) / sizeof(origs[0]); i++) {
            snprintf(pstr, sizeof(pstr), "rate = %.17e", origs[i]);
            ret = cfg_get_double(pstr, "rate", &rt);
            if (ret <= 0 || !dbl_same(origs[i], rt))
                TEST_ERROR;
        }
    }
    PASSED();

    /* --- Malformed input ------------------------------------------------- */

    TESTING("H5Zconfig_get_int: missing '=' is a parse error");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("level6", "level", &ival);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: empty value after '=' is a parse error");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("level =", "level", &ival);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: unterminated double-quote is a parse error");
    H5E_BEGIN_TRY
    {
        vsz = sizeof(vbuf);
        ret = cfg_get_str("name = \"hello", "name", vbuf, &vsz);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: unterminated single-quote is a parse error");
    H5E_BEGIN_TRY
    {
        vsz = sizeof(vbuf);
        ret = cfg_get_str("name = 'hello", "name", vbuf, &vsz);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    /* --- Boolean edge cases ---------------------------------------------- */

    TESTING("H5Zconfig_get_bool: uppercase TRUE is rejected (TOML case-sensitive)");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_bool("flag = TRUE", "flag", &bval);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_bool: integer 1 is a type error (not a boolean)");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_bool("flag = 1", "flag", &bval);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    /* --- Miscellaneous value content ------------------------------------- */

    TESTING("H5Zconfig_get_int: single-character key");
    ret = cfg_get_int("x = 7", "x", &ival);
    if (ret <= 0 || ival != 7)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: equals sign inside quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("expr = \"a=b\"", "expr", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "a=b") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: backslash-n escape in double-quoted value");
    vsz = sizeof(vbuf);
    ret = cfg_get_str("msg = \"line1\\nline2\"", "msg", vbuf, &vsz);
    if (ret <= 0 || strcmp(vbuf, "line1\nline2") != 0)
        TEST_ERROR;
    PASSED();

    /* --- H5Zconfig_get_str buffer-size edge cases ------------------------ */

    TESTING("H5Zconfig_get_str: size-query (buf=NULL sets *buf_size)");
    vsz = 0;
    ret = cfg_get_str("name = \"hello\"", "name", NULL, &vsz);
    if (ret <= 0 || vsz != 5) /* "hello" is 5 chars */
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: buf_size=1 returns overflow error but sets *buf_size");
    {
        char   tiny[1];
        size_t tsz = 1;
        H5E_BEGIN_TRY
        {
            ret = cfg_get_str("name = \"hello\"", "name", tiny, &tsz);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
        if (tsz != 5) /* *buf_size still updated to required length */
            TEST_ERROR;
    }
    PASSED();

    return 0;

error:
    return -1;
}

/* One parsed handle serves many lookups; empty strings and key validation */
static int
test_config_handle(void)
{
    const char   *known[]       = {"level", "mode", "opt.fast", NULL};
    const char   *short_known[] = {"level", NULL};
    H5Z_config_t *cfg           = NULL;
    int64_t       ival          = 0;
    bool          bval          = false;
    herr_t        ret;

    TESTING("H5Z_config_t: one handle, several lookups");
    if (NULL == (cfg = H5Zconfig_parse("level = 6, mode = 2, opt = {fast = true}")))
        TEST_ERROR;
    if (H5Zconfig_get_int(cfg, "level", &ival) <= 0 || ival != 6)
        TEST_ERROR;
    if (H5Zconfig_get_int(cfg, "mode", &ival) <= 0 || ival != 2)
        TEST_ERROR;
    if (H5Zconfig_get_bool(cfg, "opt.fast", &bval) <= 0 || !bval)
        TEST_ERROR;
    if (H5Zconfig_has_key(cfg, "missing") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_validate_keys: known, nested and unknown keys");
    if (H5Zconfig_validate_keys(cfg, known) < 0)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_validate_keys(cfg, short_known);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    TESTING("H5Z_config_t: empty string has no keys and validates");
    if (NULL == (cfg = H5Zconfig_parse("")))
        TEST_ERROR;
    if (H5Zconfig_has_key(cfg, "level") != 0)
        TEST_ERROR;
    if (H5Zconfig_validate_keys(cfg, short_known) < 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    TESTING("H5Z_config_t: malformed string fails to parse");
    H5E_BEGIN_TRY
    {
        cfg = H5Zconfig_parse("level = ");
    }
    H5E_END_TRY
    if (cfg != NULL)
        TEST_ERROR;
    PASSED();

    return 0;

error:
    H5Zconfig_close(cfg);
    return -1;
}

/* True if PARAMS fails to parse */
static bool
parse_fails(const char *params)
{
    H5Z_config_t *cfg = NULL;

    H5E_BEGIN_TRY
    {
        cfg = H5Zconfig_parse(params);
    }
    H5E_END_TRY
    if (cfg) {
        H5Zconfig_close(cfg);
        return false;
    }
    return true;
}

/* What walk_messages() looks for in the error stack */
typedef struct {
    const char *want;    /* Text some message must contain */
    bool        found;   /* WANT was seen */
    bool        control; /* Some message contains a control character */
} walk_messages_t;

static herr_t
walk_messages(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err, void *_udata)
{
    walk_messages_t *udata = (walk_messages_t *)_udata;
    const char      *p;

    if (strstr(err->desc, udata->want))
        udata->found = true;
    for (p = err->desc; *p; p++)
        if ((unsigned char)*p < 0x20 || *p == 0x7f ||
            ((unsigned char)*p == 0xc2 && (unsigned char)p[1] < 0xa0))
            udata->control = true;
    return 0;
}

/* Return true if parsing PARAMS, or validating it against the key "level",
 * fails with WANT in a message and no control characters in any message */
static bool
fails_with_message(const char *params, const char *want)
{
    const char *const known[] = {"level", NULL};
    walk_messages_t   udata   = {want, false, false};
    H5Z_config_t     *cfg;
    herr_t            status = FAIL;

    H5E_BEGIN_TRY
    {
        if (NULL != (cfg = H5Zconfig_parse(params)))
            status = H5Zconfig_validate_keys(cfg, known);
    }
    H5E_END_TRY
    if (status >= 0 || H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, walk_messages, &udata) < 0)
        udata.found = false;
    if (cfg)
        H5Zconfig_close(cfg);

    return udata.found && !udata.control;
}

/* Input the wrapper must reject, and edge cases it must accept */
static int
test_config_strict_input(void)
{
    H5Z_config_t *cfg  = NULL;
    int64_t       ival = 0;

    TESTING("H5Zconfig_parse: '}' cannot close the table early");
    if (!parse_fails("a = 1}\nevil = 2\n#"))
        TEST_ERROR;
    if (!parse_fails("a = 1}\n[evil]\nx = 1\n#"))
        TEST_ERROR;
    if (!parse_fails("a = 1} # junk"))
        TEST_ERROR;
    if (!parse_fails("a = 1}, b = {"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: deep nesting is rejected");
    {
        /* tomlc17 stops at 30 levels.  Before R261116 each "[k]" header
         * lowered its count, defeating the limit. */
        const struct {
            const char *start;
            size_t      depth;
            bool        fails;
        } nests[] = {{"x = ", 25, false},
                     {"x = ", 40, true},
                     {"x = ", 400, true},
                     {"}\n[k0]\n[k1]\n[k2]\nx = ", 40, true}};
        char   str[1024];
        size_t i, len;

        for (i = 0; i < sizeof(nests) / sizeof(nests[0]); i++) {
            strcpy(str, nests[i].start);
            len = strlen(str);
            memset(str + len, '[', nests[i].depth);
            memset(str + len + nests[i].depth, ']', nests[i].depth);
            str[len + 2 * nests[i].depth] = '\0';
            if (parse_fails(str) != nests[i].fails)
                TEST_ERROR;
        }
    }
    PASSED();

    TESTING("H5Zconfig_parse: '{' without a closing '}' is rejected");
    if (!parse_fails("{a = 1"))
        TEST_ERROR;
    if (!parse_fails("{"))
        TEST_ERROR;
    PASSED();

    /* tomlc17 accepts these, but a TOML v1.0 reader of the file would not */
    TESTING("H5Zconfig_parse: syntax added by TOML v1.1 is rejected");
    {
        const char *const v11[] = {"a = 1 # comment",
                                   "a = 1 # }, b = 2",
                                   "a = 1, # comment\nb = 2",
                                   "t = {a = 1 # comment\n}",
                                   "a = 1,",
                                   "a = 1 , ",
                                   "t = {a = 1,}",
                                   "t = {a = 1, }, b = 2",
                                   "x = [{a = 1,}]",
                                   "a = 1,\nb = 2",
                                   "a = 1\n, b = 2",
                                   "a =\n1",
                                   "a = 1,\r\nb = 2",
                                   "t = {\na = 1}",
                                   "x = [{\na = 1}]",
                                   "s = \"\\x41\"",
                                   "s = \"\\e\"",
                                   "s = \"\"\"\\x41\"\"\"",
                                   "\"\\x41\" = 1",
                                   "t = 07:32",
                                   "t = 1979-05-27T07:32",
                                   "t = 1979-05-27 07:32",
                                   "t = 1979-05-27T07:32Z",
                                   "t = 1979-05-27T07:32-07:00",
                                   "x = [07:32]"};
        size_t            i;

        for (i = 0; i < sizeof(v11) / sizeof(v11[0]); i++)
            if (!parse_fails(v11[i])) {
                H5_FAILED();
                printf("    accepted: %s\n", v11[i]);
                goto error;
            }
        if (!fails_with_message("a = 1 # comment", "comment") ||
            !fails_with_message("a = 1,", "trailing comma") ||
            !fails_with_message("a = 1,\nb = 2", "newline") ||
            !fails_with_message("s = \"\\x41\"", "'\\x'") ||
            !fails_with_message("t = 07:32", "without seconds"))
            TEST_ERROR;
    }
    PASSED();

    TESTING("H5Zconfig_parse: similar TOML v1.0 syntax is accepted");
    {
        const char *const v10[] = {"s = \"# , }\", a = 1",
                                   "s = '# \\x41 \\e ,', a = 1",
                                   "s = \"\\\\x41 \\\\e\", a = 1",
                                   "s = \"\"\"x\ny # \"\" z\"\"\"\"\", a = 1",
                                   "s = '''\n'x' \\x41'''', a = 1",
                                   "\"#\" = 0, a = 1",
                                   "x = [1, # comment, ]\n 2,\n], a = 1",
                                   "x = [\n{b = 1},\n], a = 1",
                                   "t = 07:32:00, a = 1",
                                   "t = 1979-05-27T07:32:00Z, a = 1",
                                   "t = 1979-05-27 07:32:00.5-07:00, a = 1",
                                   "x = [07:32:00,07:32:01.25], a = 1",
                                   "s = \"07:32\", a = 1",
                                   "d = 1979-05-27, a = 1"};
        size_t            i;

        for (i = 0; i < sizeof(v10) / sizeof(v10[0]); i++)
            if (cfg_get_int(v10[i], "a", &ival) <= 0 || ival != 1) {
                H5_FAILED();
                printf("    rejected: %s\n", v10[i]);
                goto error;
            }
    }
    PASSED();

    TESTING("H5Zconfig_parse: doubled outer braces are rejected");
    if (!parse_fails("{{a = 1}}") || !parse_fails("{ {a = 1} }") || !parse_fails("{{}}"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: surrounding newlines are ignored");
    if (cfg_get_int("{a = 1}\n", "a", &ival) <= 0 || ival != 1)
        TEST_ERROR;
    if (cfg_get_int("\r\n{a = 2}\r\n", "a", &ival) <= 0 || ival != 2)
        TEST_ERROR;
    if (cfg_get_int("a = 3\n", "a", &ival) <= 0 || ival != 3)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: invalid UTF-8 is rejected");
    if (!parse_fails("s = \"\xff\xfe\"") || !parse_fails("s = \"\xc0\xaf\""))
        TEST_ERROR;
    if (cfg_has_key("s = \"\xc3\xa9\"", "s") <= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: empty quoted key is rejected");
    if (!parse_fails("\"\" = 1") || !parse_fails("\"\" = {level = 9}"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: quoted key with '.' or NUL is rejected");
    if (!parse_fails("\"a.b\" = 1"))
        TEST_ERROR;
    if (!parse_fails("t = {\"a.b\" = 1}"))
        TEST_ERROR;
    if (!parse_fails("\"a\\u0000b\" = 1"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: string value with NUL is rejected");
    if (!parse_fails("s = \"ok\\u0000hidden\""))
        TEST_ERROR;
    if (!parse_fails("s = [\"ok\", \"x\\u0000y\"]"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: NULL, braces only and blanks give no keys");
    {
        const char *empties[] = {"{}", "{ }", "   ", " { } "};
        size_t      i;

        if (NULL == (cfg = H5Zconfig_parse(NULL)))
            TEST_ERROR;
        if (H5Zconfig_has_key(cfg, "a") != 0)
            TEST_ERROR;
        H5Zconfig_close(cfg);
        cfg = NULL;
        for (i = 0; i < sizeof(empties) / sizeof(empties[0]); i++) {
            if (NULL == (cfg = H5Zconfig_parse(empties[i])))
                TEST_ERROR;
            if (H5Zconfig_has_key(cfg, "a") != 0)
                TEST_ERROR;
            H5Zconfig_close(cfg);
            cfg = NULL;
        }
        if (H5Zconfig_close(NULL) < 0)
            TEST_ERROR;
    }
    PASSED();

    return 0;

error:
    H5Zconfig_close(cfg);
    return -1;
}

/* H5Z_CONFIG_STRING_MAX, H5Z_CONFIG_MAX_PARAMS and H5Z_CONFIG_MAX_KEY_PATH */
static int
test_config_limits(void)
{
    char         *buf = NULL;
    char          key[H5Z_CONFIG_MAX_KEY_PATH + 2];
    const char   *long_known[] = {key, NULL};
    H5Z_config_t *cfg          = NULL;
    size_t        len;
    int           i;
    herr_t        ret;

    if (NULL == (buf = (char *)malloc(H5Z_CONFIG_STRING_MAX + 2)))
        TEST_ERROR;

    TESTING("H5Zconfig_parse: H5Z_CONFIG_STRING_MAX bytes parse, one more fails");
    /* k = "xxx...x" with the total length exactly H5Z_CONFIG_STRING_MAX */
    strcpy(buf, "k = \"");
    len = strlen(buf);
    memset(buf + len, 'x', H5Z_CONFIG_STRING_MAX - len - 1);
    buf[H5Z_CONFIG_STRING_MAX - 1] = '"';
    buf[H5Z_CONFIG_STRING_MAX]     = '\0';
    if (strlen(buf) != H5Z_CONFIG_STRING_MAX || NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg                            = NULL;
    buf[H5Z_CONFIG_STRING_MAX - 1] = 'x';
    buf[H5Z_CONFIG_STRING_MAX]     = '"';
    buf[H5Z_CONFIG_STRING_MAX + 1] = '\0';
    if (!parse_fails(buf))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: H5Z_CONFIG_MAX_PARAMS keys parse, one more fails");
    buf[0] = '\0';
    for (i = 0; i < H5Z_CONFIG_MAX_PARAMS; i++)
        snprintf(buf + strlen(buf), H5Z_CONFIG_STRING_MAX - strlen(buf), "%sk%d = %d", i ? ", " : "", i, i);
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    snprintf(buf + strlen(buf), H5Z_CONFIG_STRING_MAX - strlen(buf), ", extra = 1");
    if (!parse_fails(buf))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: keys in nested tables count toward the limit");
    strcpy(buf, "t = {");
    for (i = 0; i < H5Z_CONFIG_MAX_PARAMS; i++)
        snprintf(buf + strlen(buf), H5Z_CONFIG_STRING_MAX - strlen(buf), "%sk%d = %d", i ? ", " : "", i, i);
    strcat(buf, "}");
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    strcat(buf, ", u = {v = 1}");
    if (!parse_fails(buf))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_parse: an array or empty table counts as one parameter");
    buf[0] = '\0';
    for (i = 0; i < H5Z_CONFIG_MAX_PARAMS - 1; i++)
        snprintf(buf + strlen(buf), H5Z_CONFIG_STRING_MAX - strlen(buf), "k%d = %d, ", i, i);
    strcat(buf, "a = [1, 2, 3]");
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    strcat(buf, ", e = {}");
    if (!parse_fails(buf))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_*: H5Z_CONFIG_MAX_KEY_PATH bytes work, one more is an error");
    memset(key, 'k', H5Z_CONFIG_MAX_KEY_PATH);
    key[H5Z_CONFIG_MAX_KEY_PATH] = '\0';
    snprintf(buf, H5Z_CONFIG_STRING_MAX, "%s = 1", key);
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    if (H5Zconfig_has_key(cfg, key) <= 0)
        TEST_ERROR;
    if (H5Zconfig_validate_keys(cfg, long_known) < 0)
        TEST_ERROR;
    key[H5Z_CONFIG_MAX_KEY_PATH]     = 'k';
    key[H5Z_CONFIG_MAX_KEY_PATH + 1] = '\0';
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_has_key(cfg, key);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;

    /* A longer key or dotted path parses but cannot be validated, even if
     * it is in the list of known keys */
    snprintf(buf, H5Z_CONFIG_STRING_MAX, "%s = 1", key);
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_validate_keys(cfg, long_known);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg    = NULL;
    key[1] = '.';
    snprintf(buf, H5Z_CONFIG_STRING_MAX, "%s = 1", key);
    if (NULL == (cfg = H5Zconfig_parse(buf)))
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_validate_keys(cfg, long_known);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    free(buf);
    return 0;

error:
    H5Zconfig_close(cfg);
    free(buf);
    return -1;
}

/* H5Zconfig_validate_keys with dotted keys and empty tables */
static int
test_config_validate_more(void)
{
    const char   *dotted[] = {"opt.fast", NULL};
    const char   *level[]  = {"level", NULL};
    const char   *opt[]    = {"opt", NULL};
    H5Z_config_t *cfg      = NULL;
    herr_t        ret;

    TESTING("H5Zconfig_validate_keys: dotted form matches a dotted path");
    if (NULL == (cfg = H5Zconfig_parse("opt.fast = true")))
        TEST_ERROR;
    if (H5Zconfig_validate_keys(cfg, dotted) < 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    TESTING("H5Zconfig_validate_keys: unknown nested keys are rejected");
    {
        const struct {
            const char        *params;
            const char *const *known;
        } bad[] = {{"opt = {fast = true, typo = 1}", dotted}, {"opt.fast = true", opt}, {"opt = 1", dotted}};
        size_t i;

        for (i = 0; i < sizeof(bad) / sizeof(bad[0]); i++) {
            if (NULL == (cfg = H5Zconfig_parse(bad[i].params)))
                TEST_ERROR;
            H5E_BEGIN_TRY
            {
                ret = H5Zconfig_validate_keys(cfg, bad[i].known);
            }
            H5E_END_TRY
            if (ret >= 0)
                TEST_ERROR;
            H5Zconfig_close(cfg);
            cfg = NULL;
        }
    }
    PASSED();

    TESTING("H5Zconfig_validate_keys: unknown empty table is rejected");
    if (NULL == (cfg = H5Zconfig_parse("level = 1, unknown = {}")))
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_validate_keys(cfg, level);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    TESTING("H5Zconfig_validate_keys: known empty table is accepted");
    if (NULL == (cfg = H5Zconfig_parse("opt = {}")))
        TEST_ERROR;
    if (H5Zconfig_validate_keys(cfg, opt) < 0)
        TEST_ERROR;
    H5Zconfig_close(cfg);
    cfg = NULL;
    PASSED();

    return 0;

error:
    H5Zconfig_close(cfg);
    return -1;
}

/* Accessor argument checks, type mismatches and the int64_t range */
static int
test_config_accessor_errors(void)
{
    const char *not_int[]    = {"v = \"6\"", "v = 6.0", "v = true", "v = [6]", "v = {a = 6}"};
    const char *not_double[] = {"v = \"1.5\"", "v = true", "v = [1.5]", "v = 9007199254740993",
                                "v = -9007199254740993"};
    const char *known[]      = {"v", NULL};
    int64_t     ival         = 42;
    double      dval         = 42.0;
    herr_t      ret;
    size_t      i;

    TESTING("H5Zconfig_get_int: non-integer values are type errors");
    for (i = 0; i < sizeof(not_int) / sizeof(not_int[0]); i++) {
        H5E_BEGIN_TRY
        {
            ret = cfg_get_int(not_int[i], "v", &ival);
        }
        H5E_END_TRY
        if (ret >= 0 || !cfg_parsed || ival != 42)
            TEST_ERROR;
    }
    PASSED();

    TESTING("H5Zconfig_get_double: non-numeric and inexact values are errors");
    for (i = 0; i < sizeof(not_double) / sizeof(not_double[0]); i++) {
        H5E_BEGIN_TRY
        {
            ret = cfg_get_double(not_double[i], "v", &dval);
        }
        H5E_END_TRY
        if (ret >= 0 || !cfg_parsed || !dbl_same(dval, 42.0))
            TEST_ERROR;
    }
    PASSED();

    TESTING("H5Zconfig_get_double: integers up to 2^53 are converted");
    if (cfg_get_double("v = 8", "v", &dval) <= 0 || !dbl_same(dval, 8.0))
        TEST_ERROR;
    if (cfg_get_double("v = -8", "v", &dval) <= 0 || !dbl_same(dval, -8.0))
        TEST_ERROR;
    if (cfg_get_double("v = 9007199254740992", "v", &dval) <= 0 || !dbl_same(dval, 9007199254740992.0))
        TEST_ERROR;
    if (cfg_get_double("v = -9007199254740992", "v", &dval) <= 0 || !dbl_same(dval, -9007199254740992.0))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_int: int64_t limits; larger values fail to parse");
    if (cfg_get_int("v = 9223372036854775807", "v", &ival) <= 0 || ival != INT64_MAX)
        TEST_ERROR;
    if (cfg_get_int("v = -9223372036854775808", "v", &ival) <= 0 || ival != INT64_MIN)
        TEST_ERROR;
    if (!parse_fails("v = 9223372036854775808") || !parse_fails("v = 0xffffffffffffffff"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_*: NULL and empty arguments are errors");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_int("v = 1", "v", NULL);
        if (ret < 0)
            ret = cfg_get_double("v = 1.0", "v", NULL);
        if (ret < 0)
            ret = cfg_get_bool("v = true", "v", NULL);
        if (ret < 0)
            ret = cfg_has_key("v = 1", "");
        if (ret < 0)
            ret = cfg_has_key(NULL, "v");
        if (ret < 0)
            ret = H5Zconfig_validate_keys(NULL, known);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    return 0;

error:
    return -1;
}

/* H5Zconfig_close() refuses a config that belongs to the library, as passed
 * to a set_config callback */
static int
test_config_ownership(void)
{
    H5Z_config_t *cfg  = NULL;
    int64_t       ival = 0;
    hid_t         sid  = H5I_INVALID_HID;
    herr_t        ret;

    TESTING("H5Zconfig_close: library-owned config is rejected");
    if (NULL == (cfg = H5Z_config_parse("level = 6")))
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Zconfig_close(cfg);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    /* Still usable */
    if (H5Zconfig_get_int(cfg, "level", &ival) <= 0 || ival != 6)
        TEST_ERROR;
    if (H5Z_config_close(cfg) < 0)
        TEST_ERROR;
    PASSED();

    /* The library must shut down and restart, and the config stay valid */
    TESTING("H5Zconfig_parse: config left open across H5close");
    if (NULL == (cfg = H5Zconfig_parse("level = 6")))
        TEST_ERROR;
    if (H5close() < 0)
        TEST_ERROR;
    if ((sid = H5Screate(H5S_SCALAR)) < 0 || H5Sclose(sid) < 0)
        TEST_ERROR;
    if (H5Zconfig_get_int(cfg, "level", &ival) <= 0 || ival != 6)
        TEST_ERROR;
    if (H5Zconfig_close(cfg) < 0)
        TEST_ERROR;
    PASSED();

    return 0;

error:
    return -1;
}

/* H5Z_canonicalize_params() accepts exactly what H5Zconfig_parse() does */
static int
test_canonicalize_params(void)
{
    const struct {
        const char *in;
        const char *out;
    } cases[]    = {{" { a = 1 } \n", "a = 1"},           {"a = 1", "a = 1"},
                    {"\ta = {b = 1}\r\n", "a = {b = 1}"}, {"{}", ""},
                    {" {{a = 1}} ", "{{a = 1}}"},         {"{a = 1", "{a = 1"}};
    char  *canon = NULL;
    size_t i;

    TESTING("H5Z_canonicalize_params: outer braces and whitespace");
    for (i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
        if (NULL == (canon = H5Z_canonicalize_params(cases[i].in)))
            TEST_ERROR;
        if (strcmp(canon, cases[i].out) != 0)
            TEST_ERROR;
        if (parse_fails(cases[i].in) != parse_fails(canon))
            TEST_ERROR;
        canon = (char *)H5MM_xfree(canon);
    }
    PASSED();

    return 0;

error:
    H5MM_xfree(canon);
    return -1;
}

/* H5Zconfig_get_str at and around the exact buffer size */
static int
test_config_get_str_sizes(void)
{
    const char *params = "name = \"hello\"";
    char        buf[8];
    size_t      sz;
    htri_t      ret;

    TESTING("H5Zconfig_get_str: buffer of exactly length+1 succeeds");
    sz = 6;
    memset(buf, 'X', sizeof(buf));
    if (cfg_get_str(params, "name", buf, &sz) <= 0 || sz != 5 || strcmp(buf, "hello") != 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: buffer of length fails and is left unchanged");
    sz = 5;
    memset(buf, 'X', sizeof(buf));
    H5E_BEGIN_TRY
    {
        ret = cfg_get_str(params, "name", buf, &sz);
    }
    H5E_END_TRY
    if (ret >= 0 || sz != 5 || buf[0] != 'X' || buf[4] != 'X')
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: NULL buf_size is rejected");
    H5E_BEGIN_TRY
    {
        ret = cfg_get_str(params, "name", NULL, NULL);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = cfg_get_str(params, "name", buf, NULL);
    }
    H5E_END_TRY
    if (ret >= 0 || !cfg_parsed)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig_get_str: empty value and absent key");
    sz = 1;
    if (cfg_get_str("name = \"\"", "name", buf, &sz) <= 0 || sz != 0 || buf[0] != '\0')
        TEST_ERROR;
    sz = 5;
    if (cfg_get_str(params, "other", buf, &sz) != 0 || sz != 5)
        TEST_ERROR;
    PASSED();

    return 0;

error:
    return -1;
}

/* Text from the parameter string is made printable in error messages */
static int
test_config_error_messages(void)
{
    char   str[1024];
    char   want[256];
    size_t i;

    TESTING("H5Zconfig error messages: control characters are escaped");
    if (!fails_with_message("\"a\\u001b[31mb\" = 1", "'a\\x1b[31mb'"))
        TEST_ERROR;
    if (!fails_with_message("\"a\\n\\u007f\" = 1", "'a\\x0a\\x7f'"))
        TEST_ERROR;
    if (!fails_with_message("\"a\\u009bb\" = 1", "'a\\xc2\\x9bb'"))
        TEST_ERROR;
    /* A bad key and the table that contains it */
    if (!fails_with_message("\"t\\u001b\" = {\"a.\\u001b\" = 1}", "'a.\\x1b'") ||
        !fails_with_message("\"t\\u001b\" = {\"a.\\u001b\" = 1}", "'t\\x1b'"))
        TEST_ERROR;
    /* An error from the TOML parser */
    if (!fails_with_message("\"a\\u001b\" = 1, \"a\\u001b\" = 2", "TOML parse error"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig error messages: other text is unchanged");
    if (!fails_with_message("lvl = 1", "'lvl'") || !fails_with_message("t = {lvl = 1}", "'t.lvl'"))
        TEST_ERROR;
    /* U+00E9, and U+00A0, the first character after the control characters */
    if (!fails_with_message("\"\xc3\xa9\" = 1", "'\xc3\xa9'") ||
        !fails_with_message("\"\xc2\xa0\" = 1", "'\xc2\xa0'"))
        TEST_ERROR;
    PASSED();

    TESTING("H5Zconfig error messages: a long key is cut");
    /* 124 bytes fit before the "..." */
    memset(str, 'k', 200);
    strcpy(str + 200, " = 1");
    memset(want, 'k', 124);
    strcpy(want + 124, "...'");
    if (!fails_with_message(str, want))
        TEST_ERROR;
    /* The cut does not split a two-byte character: 'k' and 61 of them fit */
    str[0]  = '"';
    str[1]  = 'k';
    want[0] = '\'';
    want[1] = 'k';
    for (i = 0; i < 80; i++)
        memcpy(str + 2 + 2 * i, "\xc3\xa9", 2);
    strcpy(str + 162, "\" = 1");
    for (i = 0; i < 61; i++)
        memcpy(want + 2 + 2 * i, "\xc3\xa9", 2);
    strcpy(want + 124, "...'");
    if (!fails_with_message(str, want))
        TEST_ERROR;
    PASSED();

    return 0;

error:
    return -1;
}

/* Floats parse with '.' under a comma-decimal locale, and the caller's locale
 * is left as it was.  Set HDF5_REQUIRE_LOCALE_TEST to fail rather than skip
 * when no comma-decimal locale is installed. */
static int
test_config_locale(void)
{
    const char *names[] = {"de_DE.UTF-8", "de_DE.utf8", "de_DE",          "fr_FR.UTF-8",
                           "fr_FR.utf8",  "fr_FR",      "German_Germany", "French_France"};
    const char *cur;
    char       *saved = NULL;
    double      dval  = 0.0;
    bool        found = false;
    size_t      i;

    TESTING("H5Zconfig_get_double: '.' parses under a comma-decimal locale");

    if (NULL == (cur = setlocale(LC_NUMERIC, NULL)) || NULL == (saved = strdup(cur)))
        TEST_ERROR;
    for (i = 0; i < sizeof(names) / sizeof(names[0]) && !found; i++)
        if (setlocale(LC_NUMERIC, names[i]) && strcmp(localeconv()->decimal_point, ",") == 0)
            found = true;
    if (!found) {
        setlocale(LC_NUMERIC, saved);
        free(saved);
        if (getenv("HDF5_REQUIRE_LOCALE_TEST")) {
            H5_FAILED();
            puts("    no comma-decimal locale installed (HDF5_REQUIRE_LOCALE_TEST is set)");
            return -1;
        }
        SKIPPED();
        puts("    no comma-decimal locale installed");
        return 0;
    }

    if (cfg_get_double("rate = 1.5", "rate", &dval) <= 0 || !dbl_same(dval, 1.5))
        TEST_ERROR;
    if (strcmp(localeconv()->decimal_point, ",") != 0)
        TEST_ERROR;
    if (!parse_fails("rate = 1,5"))
        TEST_ERROR;
    if (strcmp(localeconv()->decimal_point, ",") != 0)
        TEST_ERROR;

    setlocale(LC_NUMERIC, saved);
    free(saved);
    PASSED();
    return 0;

error:
    if (saved) {
        setlocale(LC_NUMERIC, saved);
        free(saved);
    }
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pappend_filter / H5Pget_filter_params_by_idx callback contract tests
 * ---------------------------------------------------------------------- */
static int
test_callback_contracts(void)
{
    hid_t  dcpl = H5I_INVALID_HID;
    char   pbuf[256];
    size_t plen;
    htri_t deflate_avail;

    if ((deflate_avail = H5Zfilter_avail(H5Z_FILTER_DEFLATE)) < 0)
        TEST_ERROR;

    TESTING("H5Pappend_filter: deflate with level=6");
    if (deflate_avail) {
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        {
            H5Z_params_t _p = H5Z_PARAMS_STR("level=6");
            if (H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p) < 0)
                TEST_ERROR;
        }
        if (H5Pget_nfilters(dcpl) != 1)
            TEST_ERROR;
        H5Pclose(dcpl);
        dcpl = H5I_INVALID_HID;
        PASSED();
    }
    else
        SKIPPED();

    TESTING("H5Pappend_filter: deflate default (no params)");
    if (deflate_avail) {
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, NULL) < 0)
            TEST_ERROR;
        H5Pclose(dcpl);
        dcpl = H5I_INVALID_HID;
        PASSED();
    }
    else
        SKIPPED();

    TESTING("H5Pappend_filter: shuffle (no params)");
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, H5Z_FILTER_SHUFFLE, 0, NULL) < 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter: shuffle rejects params");
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        H5Z_params_t _p  = H5Z_PARAMS_STR("blocksize=8");
        herr_t       ret = H5Pappend_filter(dcpl, H5Z_FILTER_SHUFFLE, 0, &_p);
        if (ret >= 0)
            TEST_ERROR;
    }
    H5E_END_TRY
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pget_filter_params_by_idx: deflate level=9");
    if (deflate_avail) {
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        {
            H5Z_params_t _p = H5Z_PARAMS_STR("level=9");
            if (H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p) < 0)
                TEST_ERROR;
        }
        plen = 0;
        if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
            TEST_ERROR;
        if (plen == 0)
            TEST_ERROR;
        /* The verbatim configuration string is retained and returned as-is
         * ("level=9"), taking precedence over the get_config reconstruction. */
        if (strcmp(pbuf, "level=9") != 0)
            TEST_ERROR;
        H5Pclose(dcpl);
        dcpl = H5I_INVALID_HID;
        PASSED();
    }
    else
        SKIPPED();

    TESTING("H5Pget_filter_params_by_idx: fallback for filter without get_config");
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, H5Z_FILTER_SHUFFLE, 0, NULL) < 0)
        TEST_ERROR;
    plen = 0;
    /* Fletcher32 has no get_config, should fall back to cd_values= format */
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter: invalid level rejects");
    if (deflate_avail) {
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        H5E_BEGIN_TRY
        {
            H5Z_params_t _p  = H5Z_PARAMS_STR("level=99");
            herr_t       ret = H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p);
            if (ret >= 0)
                TEST_ERROR;
        }
        H5E_END_TRY
        H5Pclose(dcpl);
        dcpl = H5I_INVALID_HID;
        PASSED();
    }
    else
        SKIPPED();

    return 0;

error:
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    return -1;
}

/* -----------------------------------------------------------------------
 * cd_values from the string API work with H5Pget_filter_by_id2 +
 * H5Pmodify_filter
 * ---------------------------------------------------------------------- */

static int
test_modify_filter_pattern(void)
{
    hid_t    dcpl_orig = H5I_INVALID_HID;
    hid_t    dcpl      = H5I_INVALID_HID;
    unsigned flags;
    size_t   cd_nelmts;
    unsigned cd_values[8];
    char     name[64];
    unsigned config;

    TESTING("modify filter params: H5Pget_filter_by_id2 + H5Pmodify_filter");

    if (H5Zfilter_avail(H5Z_FILTER_DEFLATE) <= 0) {
        SKIPPED();
        puts("    deflate filter not available");
        return 0;
    }

    /* Build original DCPL with deflate level=6 via string API */
    if ((dcpl_orig = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("level=6");
        if (H5Pappend_filter(dcpl_orig, H5Z_FILTER_DEFLATE, 0, &_p) < 0)
            TEST_ERROR;
    }

    /* Copy it - simulates a caller receiving a DCPL they did not create */
    if ((dcpl = H5Pcopy(dcpl_orig)) < 0)
        TEST_ERROR;

    /* Retrieve current cd_values */
    cd_nelmts = 8;
    if (H5Pget_filter_by_id2(dcpl, H5Z_FILTER_DEFLATE, &flags, &cd_nelmts, cd_values, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    if (cd_nelmts < 1)
        TEST_ERROR;

    /* Verify level=6 is present before modification */
    if (cd_values[0] != 6)
        TEST_ERROR;

    /* Bump level to 9 and write back */
    cd_values[0] = 9;
    if (H5Pmodify_filter(dcpl, H5Z_FILTER_DEFLATE, flags, cd_nelmts, cd_values) < 0)
        TEST_ERROR;

    /* Read back and confirm level=9 */
    cd_nelmts = 8;
    if (H5Pget_filter_by_id2(dcpl, H5Z_FILTER_DEFLATE, &flags, &cd_nelmts, cd_values, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    if (cd_values[0] != 9)
        TEST_ERROR;

    H5Pclose(dcpl_orig);
    H5Pclose(dcpl);
    PASSED();

    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl_orig);
        H5Pclose(dcpl);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Round-trip tests: write and read a chunked dataset configured through
 * H5Pappend_filter
 * ---------------------------------------------------------------------- */

/* Shared helper: create dataset with H5Pappend_filter, write wbuf, read back
 * into rbuf, verify every element matches.  Returns SUCCEED or FAIL. */
static herr_t
h5_run_filter_roundtrip(hid_t file, const char *dset_name, hsize_t *dims, hsize_t *chunks, int ndims,
                        H5Z_filter_t filter_id, const H5Z_params_t *params, int *wbuf, int *rbuf,
                        size_t total_elements)
{
    hid_t  sid  = H5I_INVALID_HID;
    hid_t  dcpl = H5I_INVALID_HID;
    hid_t  dset = H5I_INVALID_HID;
    size_t i;
    herr_t ret = FAIL;

    if ((sid = H5Screate_simple(ndims, dims, NULL)) < 0)
        goto done;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        goto done;
    if (H5Pset_chunk(dcpl, ndims, chunks) < 0)
        goto done;
    if (H5Pappend_filter(dcpl, filter_id, 0, params) < 0)
        goto done;

    if ((dset = H5Dcreate2(file, dset_name, H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        goto done;
    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, wbuf) < 0)
        goto done;
    H5Dclose(dset);
    dset = H5I_INVALID_HID;

    if ((dset = H5Dopen2(file, dset_name, H5P_DEFAULT)) < 0)
        goto done;
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        goto done;
    for (i = 0; i < total_elements; i++)
        if (rbuf[i] != wbuf[i])
            goto done;
    ret = SUCCEED;

done:
    if (dset != H5I_INVALID_HID)
        H5Dclose(dset);
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    if (sid != H5I_INVALID_HID)
        H5Sclose(sid);
    return ret;
}

static int
test_roundtrip_deflate(hid_t file)
{
    hsize_t dims[2]   = {32, 32};
    hsize_t chunks[2] = {8, 8};
    int    *wbuf      = NULL;
    int    *rbuf      = NULL;
    int     i;

    TESTING("Round-trip: deflate=level=6 write/read");
    if (H5Zfilter_avail(H5Z_FILTER_DEFLATE) <= 0) {
        SKIPPED();
        puts("    deflate filter not available");
        return 0;
    }
    if (NULL == (wbuf = (int *)malloc(32 * 32 * sizeof(int))) ||
        NULL == (rbuf = (int *)malloc(32 * 32 * sizeof(int))))
        TEST_ERROR;
    for (i = 0; i < 32 * 32; i++)
        wbuf[i] = i;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("level=6");
        if (h5_run_filter_roundtrip(file, "deflate_rt", dims, chunks, 2, H5Z_FILTER_DEFLATE, &_p, wbuf, rbuf,
                                    32 * 32) < 0)
            TEST_ERROR;
    }
    free(wbuf);
    free(rbuf);
    PASSED();
    return 0;

error:
    free(wbuf);
    free(rbuf);
    return -1;
}

static int
test_roundtrip_shuffle(hid_t file)
{
    hsize_t dims[1]   = {64};
    hsize_t chunks[1] = {16};
    int     wbuf[64], rbuf[64];
    int     i;

    TESTING("Round-trip: shuffle write/read");
    for (i = 0; i < 64; i++)
        wbuf[i] = i;
    if (h5_run_filter_roundtrip(file, "shuffle_rt", dims, chunks, 1, H5Z_FILTER_SHUFFLE, NULL, wbuf, rbuf,
                                64) < 0)
        TEST_ERROR;
    PASSED();
    return 0;
error:
    return -1;
}

static int
test_roundtrip_fletcher32(hid_t file)
{
    hsize_t dims[1]   = {32};
    hsize_t chunks[1] = {8};
    int     wbuf[32], rbuf[32];
    int     i;

    TESTING("Round-trip: fletcher32 write/read");
    for (i = 0; i < 32; i++)
        wbuf[i] = i * 3;
    if (h5_run_filter_roundtrip(file, "fletcher32_rt", dims, chunks, 1, H5Z_FILTER_FLETCHER32, NULL, wbuf,
                                rbuf, 32) < 0)
        TEST_ERROR;
    PASSED();
    return 0;
error:
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pappend_filter appends, as H5Pset_filter does
 * ---------------------------------------------------------------------- */
static int
test_regression_filter2_appends(void)
{
    hid_t dcpl = H5I_INVALID_HID;
    int   nfilters;

    TESTING("Regression: H5Pappend_filter appends (matches H5Pset_filter behavior)");

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, H5Z_FILTER_SHUFFLE, 0, NULL) < 0)
        TEST_ERROR;
    {
        int expected = 1;
        if (H5Zfilter_avail(H5Z_FILTER_DEFLATE) > 0) {
            H5Z_params_t _p = H5Z_PARAMS_STR("level=3");
            if (H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p) < 0)
                TEST_ERROR;
            expected = 2;
        }
        if ((nfilters = H5Pget_nfilters(dcpl)) != expected)
            TEST_ERROR;
    }

    H5Pclose(dcpl);
    PASSED();
    return 0;

error:
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    return -1;
}

/* -----------------------------------------------------------------------
 * ScaleOffset set_config / get_config round-trip
 * ---------------------------------------------------------------------- */
static int
test_scaleoffset_params(hid_t file)
{
    hid_t   dcpl      = H5I_INVALID_HID;
    hsize_t dims[1]   = {32};
    hsize_t chunks[1] = {8};
    int     wbuf[32], rbuf[32];
    char    pbuf[256];
    size_t  plen;
    int     i;

    TESTING("Round-trip: scaleoffset scale_type = \"int\", scale_factor = 0");

    /* Verify get_config round-trip on the dcpl before writing */
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk(dcpl, 1, chunks) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("scale_type = \"int\", scale_factor = 0");
        if (H5Pappend_filter(dcpl, H5Z_FILTER_SCALEOFFSET, 0, &_p) < 0)
            TEST_ERROR;
    }
    plen = 0;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (plen == 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;

    for (i = 0; i < 32; i++)
        wbuf[i] = i * 2;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("scale_type = \"int\", scale_factor = 0");
        if (h5_run_filter_roundtrip(file, "scaleoffset_rt", dims, chunks, 1, H5Z_FILTER_SCALEOFFSET, &_p,
                                    wbuf, rbuf, 32) < 0)
            TEST_ERROR;
    }
    PASSED();
    return 0;

error:
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    return -1;
}

/* -----------------------------------------------------------------------
 * scaleoffset rejects a scale_factor above INT_MAX
 * ---------------------------------------------------------------------- */
static int
test_scaleoffset_scale_factor_upper_bound(void)
{
    hid_t  dcpl = H5I_INVALID_HID;
    herr_t ret;

    TESTING("scaleoffset: scale_factor above INT_MAX is rejected");

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("scale_type = \"int\", scale_factor = 2147483648");
        H5E_BEGIN_TRY
        {
            ret = H5Pappend_filter(dcpl, H5Z_FILTER_SCALEOFFSET, 0, &_p);
        }
        H5E_END_TRY
    }
    if (ret >= 0)
        TEST_ERROR;

    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();
    return 0;

error:
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    return -1;
}

/* -----------------------------------------------------------------------
 * get_config round-trip: cd_values -> string -> cd_values
 *
 * H5Pget_filter_params_by_idx returns an entry's stored string when it has
 * one, so a filter appended with a string never exercises get_config.  Each
 * cycle therefore starts from a raw-path entry (the dedicated H5Pset_* call
 * or H5Pset_filter), reconstructs the string with get_config, feeds it back
 * through set_config, and requires identical flags and cd_values.  It then
 * clears the stored string and checks that get_config reproduces the same
 * text, i.e. the reconstruction is a fixed point.
 * ---------------------------------------------------------------------- */
#define RT_FILTER_ID 539
#define RT_MAX_CD    16

static void
rt_print_cd(const char *tag, size_t n, const unsigned cd[])
{
    size_t u;

    fprintf(stderr, "      %s (%zu):", tag, n);
    for (u = 0; u < n && u < RT_MAX_CD; u++)
        fprintf(stderr, " %u", cd[u]);
    fprintf(stderr, "\n");
}

/* Run one cycle on filter 0 of DCPL1, which must have been configured
 * through the raw path.  Returns 0 on success, -1 on failure. */
static int
rt_cycle(hid_t dcpl1, H5Z_filter_t id, const char *label)
{
    hid_t         dcpl2 = H5I_INVALID_HID;
    H5Z_config_t *cfg   = NULL;
    unsigned      f1 = 0, f2 = 0;
    size_t        n1 = RT_MAX_CD, n2 = RT_MAX_CD;
    unsigned      cd1[RT_MAX_CD], cd2[RT_MAX_CD];
    char          s1[512], s2[512];
    size_t        len = 0;

    memset(cd1, 0, sizeof(cd1));
    memset(cd2, 0, sizeof(cd2));

    /* cd_values_1 and its get_config reconstruction s' */
    if (H5Pget_filter2(dcpl1, 0, &f1, &n1, cd1, 0, NULL, NULL) != id)
        goto fail;
    if (n1 > RT_MAX_CD)
        goto fail;
    if (H5Pget_filter_params_by_idx(dcpl1, 0, s1, sizeof(s1), &len) < 0)
        goto fail;
    if (len == 0 || len >= sizeof(s1))
        goto fail;

    /* s' must be valid set_config input */
    if (NULL == (cfg = H5Zconfig_parse(s1)))
        goto fail;
    if (H5Zconfig_close(cfg) < 0)
        goto fail;
    cfg = NULL;

    /* set_config(s') -> cd_values_2 */
    if ((dcpl2 = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        goto fail;
    {
        H5Z_params_t p = H5Z_PARAMS_STR(s1);
        if (H5Pappend_filter(dcpl2, id, f1, &p) < 0)
            goto fail;
    }
    if (H5Pget_filter2(dcpl2, 0, &f2, &n2, cd2, 0, NULL, NULL) != id)
        goto fail;
    if (f1 != f2 || n1 != n2 || (n1 > 0 && memcmp(cd1, cd2, n1 * sizeof(cd1[0])) != 0)) {
        fprintf(stderr, "\n    %s: s' = '%s'\n", label, s1);
        fprintf(stderr, "      flags: %u -> %u\n", f1, f2);
        rt_print_cd("cd_values_1", n1, cd1);
        rt_print_cd("cd_values_2", n2, cd2);
        goto fail;
    }

    /* Clear the stored string so the next read calls get_config again */
    if (H5Pmodify_filter(dcpl2, id, f2, n2, cd2) < 0)
        goto fail;
    if (H5Pget_filter_params_by_idx(dcpl2, 0, s2, sizeof(s2), &len) < 0)
        goto fail;
    if (strcmp(s1, s2) != 0) {
        fprintf(stderr, "\n    %s: get_config not a fixed point: '%s' then '%s'\n", label, s1, s2);
        goto fail;
    }

    if (H5Pclose(dcpl2) < 0)
        goto fail;
    return 0;

fail:
    H5E_BEGIN_TRY
    {
        if (cfg)
            H5Zconfig_close(cfg);
        if (dcpl2 != H5I_INVALID_HID)
            H5Pclose(dcpl2);
    }
    H5E_END_TRY
    return -1;
}

/* Test filter with an int, a double (two slots) and a bool:
 * cd_values = {level, rate bytes 0-3, rate bytes 4-7, fast} */
static herr_t
rt_set_config(const H5Z_config_t *config, unsigned H5_ATTR_UNUSED *flags, size_t *cd_nelmts,
              unsigned cd_values[], size_t cd_values_size)
{
    static const char *const known[] = {"level", "rate", "fast", NULL};
    int64_t                  level   = 1;
    double                   rate    = 1.0;
    bool                     fast    = false;

    if (H5Zconfig_validate_keys(config, known) < 0)
        return -1;
    if (H5Zconfig_get_int(config, "level", &level) < 0 || level < 0 || level > 100)
        return -1;
    if (H5Zconfig_get_double(config, "rate", &rate) < 0)
        return -1;
    if (H5Zconfig_get_bool(config, "fast", &fast) < 0)
        return -1;

    *cd_nelmts = 4;
    if (cd_values) {
        if (cd_values_size < 4)
            return -1;
        cd_values[0] = (unsigned)level;
        memcpy(&cd_values[1], &rate, sizeof(rate));
        cd_values[3] = fast ? 1 : 0;
    }
    return 0;
}

static herr_t
rt_get_config(unsigned H5_ATTR_UNUSED flags, size_t cd_nelmts, const unsigned cd_values[], char *buf,
              size_t *buf_size)
{
    double rate;
    int    n;

    if (cd_nelmts != 4)
        return -1;
    memcpy(&rate, &cd_values[1], sizeof(rate));

    /* %.16e: 17 significant digits, always a float token in TOML */
    n = snprintf(buf, buf ? *buf_size : 0, "level = %u, rate = %.16e, fast = %s", cd_values[0], rate,
                 cd_values[3] ? "true" : "false");
    if (n < 0 || (buf && (size_t)n >= *buf_size))
        return -1;
    *buf_size = (size_t)n;
    return 0;
}

static size_t
rt_filter_func(unsigned int H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
               const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx,
               hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
               const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
               void H5_ATTR_UNUSED **buf)
{
    return nbytes;
}

/* 2^exp from its bit pattern, since ldexp() can flush subnormals to zero */
static double
pow2_exact(int exp)
{
    uint64_t bits;
    double   d;

    if (exp >= -1022)
        bits = (uint64_t)(exp + 1023) << 52; /* normal: implicit leading 1 */
    else
        bits = (uint64_t)1 << (exp + 1074); /* subnormal: explicit mantissa bit */

    memcpy(&d, &bits, sizeof(d));
    return d;
}

/* False where printf()/strtod() flush subnormals to zero (e.g. FTZ/DAZ builds) */
static bool
subnormals_round_trip(void)
{
    char   probe[32];
    double smallest_subnormal = pow2_exact(-1074);
    double roundtrip;

    snprintf(probe, sizeof(probe), "%.16e", smallest_subnormal);
    roundtrip = strtod(probe, NULL);
    return memcmp(&roundtrip, &smallest_subnormal, sizeof(roundtrip)) == 0;
}

/* Tested on the bits: under DAZ a subnormal compares equal to zero */
static bool
is_subnormal(double d)
{
    uint64_t bits;

    memcpy(&bits, &d, sizeof(bits));
    return (bits & 0x7FF0000000000000ULL) == 0 && (bits & 0x000FFFFFFFFFFFFFULL) != 0;
}

static int
test_get_config_roundtrip(void)
{
    static const H5Z_class4_t rt_cls = {
        H5Z_CLASS_T_VERS_4, /* version         */
        RT_FILTER_ID,       /* id              */
        1,                  /* encoder_present */
        1,                  /* decoder_present */
        "rt_filter",        /* name            */
        NULL,               /* can_apply       */
        NULL,               /* set_local       */
        rt_filter_func,     /* filter          */
        0,                  /* feature_flags   */
        rt_set_config,      /* set_config      */
        rt_get_config,      /* get_config      */
        NULL,               /* description     */
    };
    hid_t    dcpl       = H5I_INVALID_HID;
    bool     registered = false;
    unsigned cfg_flags  = 0;
    size_t   u;

    /* --- deflate: H5Pset_deflate -> get_config -> set_config --- */
    TESTING("get_config round-trip: deflate (cd_values -> string -> cd_values)");
    if (H5Zfilter_avail(H5Z_FILTER_DEFLATE) > 0) {
        static const unsigned levels[] = {0, 1, 6, 9};

        for (u = 0; u < NELMTS(levels); u++) {
            char label[64];

            snprintf(label, sizeof(label), "deflate level %u", levels[u]);
            if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
                TEST_ERROR;
            if (H5Pset_deflate(dcpl, levels[u]) < 0)
                TEST_ERROR;
            if (rt_cycle(dcpl, H5Z_FILTER_DEFLATE, label) < 0)
                TEST_ERROR;
            if (H5Pclose(dcpl) < 0)
                TEST_ERROR;
            dcpl = H5I_INVALID_HID;
        }
        PASSED();
    }
    else
        SKIPPED();

    /* --- scale-offset: H5Pset_scaleoffset -> get_config -> set_config --- */
    TESTING("get_config round-trip: scale-offset (cd_values -> string -> cd_values)");
    {
        static const struct {
            H5Z_SO_scale_type_t type;
            int                 factor;
        } so[] = {{H5Z_SO_INT, 0},
                  {H5Z_SO_INT, 7},
                  {H5Z_SO_FLOAT_DSCALE, 3},
                  {H5Z_SO_FLOAT_ESCALE, 2},
                  {H5Z_SO_INT, INT_MAX}};

        for (u = 0; u < NELMTS(so); u++) {
            char label[64];

            snprintf(label, sizeof(label), "scale-offset type %d factor %d", (int)so[u].type, so[u].factor);
            if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
                TEST_ERROR;
            if (H5Pset_scaleoffset(dcpl, so[u].type, so[u].factor) < 0)
                TEST_ERROR;
            if (rt_cycle(dcpl, H5Z_FILTER_SCALEOFFSET, label) < 0)
                TEST_ERROR;
            if (H5Pclose(dcpl) < 0)
                TEST_ERROR;
            dcpl = H5I_INVALID_HID;
        }
    }
    PASSED();

    /* --- SZIP: H5Pset_szip -> get_config -> set_config.  This also checks
     *     that the string path stores what H5Pset_szip stores (mask bits,
     *     forced H5Z_FLAG_OPTIONAL). --- */
    TESTING("get_config round-trip: szip (cd_values -> string -> cd_values)");
    if (H5Zfilter_avail(H5Z_FILTER_SZIP) > 0 && H5Zget_filter_info(H5Z_FILTER_SZIP, &cfg_flags) >= 0 &&
        (cfg_flags & H5Z_FILTER_CONFIG_ENCODE_ENABLED)) {
        static const struct {
            unsigned mask;
            unsigned ppb;
        } sz[] = {{H5_SZIP_NN_OPTION_MASK, 16}, {H5_SZIP_EC_OPTION_MASK, 8}, {H5_SZIP_EC_OPTION_MASK, 32}};

        for (u = 0; u < NELMTS(sz); u++) {
            char label[64];

            snprintf(label, sizeof(label), "szip mask %u ppb %u", sz[u].mask, sz[u].ppb);
            if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
                TEST_ERROR;
            if (H5Pset_szip(dcpl, sz[u].mask, sz[u].ppb) < 0)
                TEST_ERROR;
            if (rt_cycle(dcpl, H5Z_FILTER_SZIP, label) < 0)
                TEST_ERROR;

            /* rt-12: the equivalent string, appended as mandatory, must store
             * exactly what H5Pset_szip stores, flags included */
            {
                hid_t        dcpl_str = H5I_INVALID_HID;
                unsigned     f_ref = 0, f_str = 0;
                size_t       n_ref = RT_MAX_CD, n_str = RT_MAX_CD;
                unsigned     cd_ref[RT_MAX_CD], cd_str[RT_MAX_CD];
                char         str[96];
                H5Z_params_t p;

                snprintf(str, sizeof(str), "coding = \"%s\", pixels_per_block = %u",
                         sz[u].mask == H5_SZIP_EC_OPTION_MASK ? "entropy" : "nn", sz[u].ppb);
                p = H5Z_PARAMS_STR(str);
                if (H5Pget_filter2(dcpl, 0, &f_ref, &n_ref, cd_ref, 0, NULL, NULL) != H5Z_FILTER_SZIP)
                    TEST_ERROR;
                if ((dcpl_str = H5Pcreate(H5P_DATASET_CREATE)) < 0)
                    TEST_ERROR;
                if (H5Pappend_filter(dcpl_str, H5Z_FILTER_SZIP, H5Z_FLAG_MANDATORY, &p) < 0) {
                    H5Pclose(dcpl_str);
                    TEST_ERROR;
                }
                if (H5Pget_filter2(dcpl_str, 0, &f_str, &n_str, cd_str, 0, NULL, NULL) != H5Z_FILTER_SZIP) {
                    H5Pclose(dcpl_str);
                    TEST_ERROR;
                }
                if (H5Pclose(dcpl_str) < 0)
                    TEST_ERROR;
                if (f_ref != f_str || n_ref != n_str ||
                    memcmp(cd_ref, cd_str, n_ref * sizeof(cd_ref[0])) != 0) {
                    fprintf(stderr, "\n    '%s': flags %u vs H5Pset_szip %u\n", str, f_str, f_ref);
                    rt_print_cd("H5Pset_szip", n_ref, cd_ref);
                    rt_print_cd("string    ", n_str, cd_str);
                    TEST_ERROR;
                }
            }

            if (H5Pclose(dcpl) < 0)
                TEST_ERROR;
            dcpl = H5I_INVALID_HID;
        }
        PASSED();
    }
    else
        SKIPPED();

    /* --- class4 test filter: int, double, bool via H5Pset_filter --- */
    TESTING("get_config round-trip: test filter with int, double, bool");
    {
        static const double rates[]       = {0.1,    1.0 / 3.0, 0x1p-36, 8.0,       -2.5,
                                             1e-300, DBL_MIN,   DBL_MAX, 0x1p-1074, 0.0};
        bool                subnormals_ok = subnormals_round_trip();

        if (H5Zregister(&rt_cls) < 0)
            TEST_ERROR;
        registered = true;

        for (u = 0; u < NELMTS(rates); u++) {
            unsigned cd[4];
            char     label[64];

            if (!subnormals_ok && is_subnormal(rates[u]))
                continue;

            cd[0] = (unsigned)(u * 7);
            memcpy(&cd[1], &rates[u], sizeof(rates[u]));
            cd[3] = (unsigned)(u & 1);
            snprintf(label, sizeof(label), "rt_filter rate %a", rates[u]);

            if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
                TEST_ERROR;
            if (H5Pset_filter(dcpl, RT_FILTER_ID, 0, 4, cd) < 0)
                TEST_ERROR;
            if (rt_cycle(dcpl, RT_FILTER_ID, label) < 0)
                TEST_ERROR;
            if (H5Pclose(dcpl) < 0)
                TEST_ERROR;
            dcpl = H5I_INVALID_HID;
        }

        if (H5Zunregister(RT_FILTER_ID) < 0)
            TEST_ERROR;
        registered = false;
    }
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        if (registered)
            H5Zunregister(RT_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pget_filter_by_id2 reports a class4 filter's registered name
 * ---------------------------------------------------------------------- */

#define TITLE_FILTER_ID 512

static size_t
title_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                  const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                  size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                  size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes; /* pass-through */
}

static int
test_filter_name_display(void)
{
    static const H5Z_class4_t title_cls = {
        H5Z_CLASS_T_VERS_4,  /* version        */
        TITLE_FILTER_ID,     /* id             */
        1,                   /* encoder_present */
        1,                   /* decoder_present */
        "test_title_filter", /* name */
        NULL,                /* can_apply      */
        NULL,                /* set_local      */
        title_filter_func,   /* filter         */
        0,                   /* feature_flags */
        NULL,                /* set_config     */
        NULL,                /* get_config     */
        NULL,                /* description    */
    };
    hid_t    dcpl = H5I_INVALID_HID;
    unsigned flags;
    unsigned cd_values[8];
    size_t   cd_nelmts;
    char     name[64];
    unsigned config;

    TESTING("name: returned by H5Pget_filter_by_id2 as filter name");

    if (H5Zregister(&title_cls) < 0)
        TEST_ERROR;

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_filter(dcpl, TITLE_FILTER_ID, 0, 0, NULL) < 0)
        TEST_ERROR;

    cd_nelmts = 8;
    if (H5Pget_filter_by_id2(dcpl, TITLE_FILTER_ID, &flags, &cd_nelmts, cd_values, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    if (strcmp(name, "test_title_filter") != 0)
        TEST_ERROR;

    H5Pclose(dcpl);
    H5Zunregister(TITLE_FILTER_ID);
    PASSED();

    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        H5Zunregister(TITLE_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Z_class4_t name field tests
 * ---------------------------------------------------------------------- */

#define NAME_FILTER_ID 513

static size_t
name_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                 const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                 size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                 size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_class4_name(void)
{
    herr_t ret;

    TESTING("H5Z_class4_t: NULL name rejected by H5Zregister");
    {
        static const H5Z_class4_t null_name_cls = {
            H5Z_CLASS_T_VERS_4, /* version        */
            NAME_FILTER_ID,     /* id             */
            1,                  /* encoder_present */
            1,                  /* decoder_present */
            NULL,               /* name - intentionally NULL to trigger error */
            NULL,               /* can_apply      */
            NULL,               /* set_local      */
            name_filter_func,   /* filter         */
            0,                  /* feature_flags */
            NULL,               /* set_config     */
            NULL,               /* get_config     */
            NULL,               /* description    */
        };
        H5E_BEGIN_TRY
        {
            ret = H5Zregister(&null_name_cls);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
    }
    PASSED();

    TESTING("H5Z_class4_t: valid name accepted by H5Zregister");
    {
        static const H5Z_class4_t valid_cls = {
            H5Z_CLASS_T_VERS_4, /* version        */
            NAME_FILTER_ID,     /* id             */
            1,                  /* encoder_present */
            1,                  /* decoder_present */
            "test_name_filter", /* name */
            NULL,               /* can_apply      */
            NULL,               /* set_local      */
            name_filter_func,   /* filter         */
            0,                  /* feature_flags */
            NULL,               /* set_config     */
            NULL,               /* get_config     */
            NULL,               /* description    */
        };
        if (H5Zregister(&valid_cls) < 0)
            TEST_ERROR;
        H5Zunregister(NAME_FILTER_ID);
    }
    PASSED();

    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Zunregister(NAME_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Additional coverage tests
 * ---------------------------------------------------------------------- */

/* 1. An empty string reaches set_config as NULL; with no set_config it is
 *    accepted */
#define FASTPATH_FILTER_ID 514
#define NOCFG_FILTER_ID    518

static int fastpath_set_config_called = 0;
static int fastpath_set_config_empty  = 0;

static herr_t
fastpath_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts, unsigned cd_values[],
                    size_t cd_values_size)
{
    (void)flags;
    (void)cd_values;
    (void)cd_values_size;
    static const char *const none[] = {NULL};

    fastpath_set_config_called = 1;
    /* has_key first: a rejected key would print an error stack */
    fastpath_set_config_empty = (config != NULL && H5Zconfig_has_key(config, "level") == 0 &&
                                 H5Zconfig_validate_keys(config, none) >= 0);
    *cd_nelmts                = 0;
    return 0;
}

static size_t
fastpath_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                     const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                     size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                     size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_empty_string_fast_path(void)
{
    static const H5Z_class4_t fp_cls = {
        H5Z_CLASS_T_VERS_4,   /* version         */
        FASTPATH_FILTER_ID,   /* id              */
        1,                    /* encoder_present */
        1,                    /* decoder_present */
        "fastpath_filter",    /* canonical_name  */
        NULL,                 /* can_apply       */
        NULL,                 /* set_local       */
        fastpath_filter_func, /* filter          */
        0,                    /* feature_flags */
        fastpath_set_config,  /* set_config      */
        NULL,                 /* get_config      */
        NULL,                 /* description     */
    };
    static const H5Z_class4_t nocfg_cls = {
        H5Z_CLASS_T_VERS_4,   /* version         */
        NOCFG_FILTER_ID,      /* id              */
        1,                    /* encoder_present */
        1,                    /* decoder_present */
        "nocfg_filter",       /* canonical_name  */
        NULL,                 /* can_apply       */
        NULL,                 /* set_local       */
        fastpath_filter_func, /* filter          */
        0,                    /* feature_flags */
        NULL,                 /* set_config      */
        NULL,                 /* get_config      */
        NULL,                 /* description     */
    };
    static const char *const blanks[] = {"   ", "{}", "{ }", " { } "};
    hid_t                    dcpl2    = H5I_INVALID_HID;
    hid_t                    dcpl     = H5I_INVALID_HID;
    herr_t                   ret;
    size_t                   i;

    /* NULL params does not call set_config */
    TESTING("H5Pappend_filter: NULL params (4th arg) takes CDVALUES path; set_config not called");
    if (H5Zregister(&fp_cls) < 0)
        TEST_ERROR;
    fastpath_set_config_called = 0;
    fastpath_set_config_empty  = 0;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, FASTPATH_FILTER_ID, 0, NULL) < 0)
        TEST_ERROR;
    if (fastpath_set_config_called != 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter: H5Z_PARAMS_STRING with NULL str invokes set_config with an empty config");
    fastpath_set_config_called = 0;
    fastpath_set_config_empty  = 0;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR(NULL);
        if (H5Pappend_filter(dcpl, FASTPATH_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
    }
    if (fastpath_set_config_called == 0)
        TEST_ERROR;
    if (fastpath_set_config_empty == 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter: empty string params invokes set_config with an empty config");
    fastpath_set_config_called = 0;
    fastpath_set_config_empty  = 0;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("");
        if (H5Pappend_filter(dcpl, FASTPATH_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
    }
    if (fastpath_set_config_called == 0)
        TEST_ERROR;
    if (fastpath_set_config_empty == 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter/H5Pmodify_filter_by_idx: blank strings are no parameters");
    for (i = 0; i < NELMTS(blanks); i++) {
        H5Z_params_t p     = H5Z_PARAMS_STR(blanks[i]);
        H5Z_params_t empty = H5Z_PARAMS_STR("");
        H5Z_params_t real  = H5Z_PARAMS_STR("level = 6");
        char         buf[32];

        /* set_config sees no keys, and no string is stored */
        fastpath_set_config_empty = 0;
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pappend_filter(dcpl, FASTPATH_FILTER_ID, 0, &p) < 0)
            TEST_ERROR;
        if (fastpath_set_config_empty == 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, buf, sizeof(buf), NULL) < 0)
            TEST_ERROR;
        if (buf[0] != '\0')
            TEST_ERROR;

        /* Same entry as for an empty string, so no "" was stored either */
        if ((dcpl2 = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pappend_filter(dcpl2, FASTPATH_FILTER_ID, 0, &empty) < 0)
            TEST_ERROR;
        if (H5Pequal(dcpl, dcpl2) != true)
            TEST_ERROR;

        /* A blank replacement clears the stored string */
        if (H5Pmodify_filter_by_idx(dcpl, 0, 0, &real) < 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, buf, sizeof(buf), NULL) < 0)
            TEST_ERROR;
        if (strcmp(buf, "level = 6") != 0)
            TEST_ERROR;
        if (H5Pmodify_filter_by_idx(dcpl, 0, 0, &p) < 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, buf, sizeof(buf), NULL) < 0)
            TEST_ERROR;
        if (buf[0] != '\0')
            TEST_ERROR;
        if (H5Pequal(dcpl, dcpl2) != true)
            TEST_ERROR;
        if (H5Pclose(dcpl2) < 0)
            TEST_ERROR;
        dcpl2 = H5I_INVALID_HID;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
    }
    H5Zunregister(FASTPATH_FILTER_ID);
    PASSED();

    TESTING("H5Pappend_filter: filter without set_config accepts NULL/empty params");
    if (H5Zregister(&nocfg_cls) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, NOCFG_FILTER_ID, 0, NULL) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("");
        if (H5Pappend_filter(dcpl, NOCFG_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
    }
    for (i = 0; i < NELMTS(blanks); i++) {
        H5Z_params_t _p = H5Z_PARAMS_STR(blanks[i]);
        if (H5Pappend_filter(dcpl, NOCFG_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
        if (H5Pmodify_filter_by_idx(dcpl, 0, 0, &_p) < 0)
            TEST_ERROR;
    }
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    PASSED();

    TESTING("H5Pappend_filter: filter without set_config rejects non-empty params");
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("level=6");
        ret             = H5Pappend_filter(dcpl, NOCFG_FILTER_ID, 0, &_p);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    H5Zunregister(NOCFG_FILTER_ID);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        if (dcpl2 != H5I_INVALID_HID)
            H5Pclose(dcpl2);
        H5Zunregister(FASTPATH_FILTER_ID);
        H5Zunregister(NOCFG_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* 2. CDVALUES path: H5Z_PARAMS_CDVALUES is passed through correctly */
#define CDVALS_FILTER_ID 515

static size_t
cdvals_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                   const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                   size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                   size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_cdvalues_path(void)
{
    static const H5Z_class4_t cdv_cls = {
        H5Z_CLASS_T_VERS_4, /* version         */
        CDVALS_FILTER_ID,   /* id              */
        1,                  /* encoder_present */
        1,                  /* decoder_present */
        "cdvals_filter",    /* canonical_name  */
        NULL,               /* can_apply       */
        NULL,               /* set_local       */
        cdvals_filter_func, /* filter          */
        0,                  /* feature_flags */
        NULL,               /* set_config      */
        NULL,               /* get_config      */
        NULL,               /* description     */
    };
    hid_t        dcpl   = H5I_INVALID_HID;
    unsigned     vals[] = {42, 99};
    H5Z_params_t p      = H5Z_PARAMS_RAW(2, vals);
    unsigned     flags2;
    unsigned     cd_out[8];
    size_t       cd_nelmts = 8;
    char         name[64];
    unsigned     config;

    TESTING("H5Pappend_filter: CDVALUES path stores raw cd_values");
    if (H5Zregister(&cdv_cls) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, CDVALS_FILTER_ID, 0, &p) < 0)
        TEST_ERROR;
    if (H5Pget_filter_by_id2(dcpl, CDVALS_FILTER_ID, &flags2, &cd_nelmts, cd_out, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    if (cd_nelmts < 2 || cd_out[0] != 42 || cd_out[1] != 99)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    H5Zunregister(CDVALS_FILTER_ID);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        H5Zunregister(CDVALS_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* 3. CDVALUES path: cd_values=NULL with cd_nelmts>0 is rejected */
static int
test_cdvalues_null_check(void)
{
    hid_t        dcpl = H5I_INVALID_HID;
    H5Z_params_t p;
    herr_t       ret;

    TESTING("H5Pappend_filter: CDVALUES with NULL pointer and nelmts>0 is rejected");
    p.type            = H5Z_PARAMS_CDVALUES;
    p.u.raw.cd_nelmts = 3;
    p.u.raw.cd_values = NULL;

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        ret = H5Pappend_filter(dcpl, H5Z_FILTER_SHUFFLE, 0, &p);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
    }
    H5E_END_TRY
    return -1;
}

/* 4. canonical_name does NOT pollute cd_values; H5Pappend_filter via
 *    H5Z_PARAMS_STRING writes only set_config's cd_values to the pipeline. */
#define CDVALS_CLEAN_FILTER_ID 516

static int64_t cdvals_clean_param_value = 0;

static herr_t
cdvals_clean_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts, unsigned cd_values[],
                        size_t cd_values_size)
{
    int64_t val = 0;
    (void)flags;
    (void)cd_values_size;
    H5Zconfig_get_int(config, "alpha", &val);
    cdvals_clean_param_value = val;
    *cd_nelmts               = 1;
    if (cd_values)
        cd_values[0] = (unsigned)val;
    return 0;
}

static size_t
cdvals_clean_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                         const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                         size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                         size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_cdvalues_no_name_pollution(void)
{
    static const H5Z_class4_t tc_cls = {
        H5Z_CLASS_T_VERS_4,       /* version         */
        CDVALS_CLEAN_FILTER_ID,   /* id              */
        1,                        /* encoder_present */
        1,                        /* decoder_present */
        "cdvals_clean_filter",    /* canonical_name  */
        NULL,                     /* can_apply       */
        NULL,                     /* set_local       */
        cdvals_clean_filter_func, /* filter          */
        0,                        /* feature_flags */
        cdvals_clean_set_config,  /* set_config      */
        NULL,                     /* get_config      */
        NULL,                     /* description     */
    };
    hid_t    dcpl = H5I_INVALID_HID;
    unsigned flags2;
    unsigned cd_out[32];
    size_t   cd_nelmts = 32;
    char     name[64];
    unsigned config;

    TESTING("canonical_name: not packed into cd_values");
    if (H5Zregister(&tc_cls) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("alpha=7");
        if (H5Pappend_filter(dcpl, CDVALS_CLEAN_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
    }
    if (H5Pget_filter_by_id2(dcpl, CDVALS_CLEAN_FILTER_ID, &flags2, &cd_nelmts, cd_out, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    /* cd_nelmts should be exactly what set_config wrote (1), with no
     * trailing canonical_name slots appended by the library. */
    if (cd_nelmts != 1)
        TEST_ERROR;
    if (cd_out[0] != 7)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    H5Zunregister(CDVALS_CLEAN_FILTER_ID);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        H5Zunregister(CDVALS_CLEAN_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* A set_config callback that breaks its contract in the way "break" asks for.
 * H5Pappend_filter and H5Pmodify_filter_by_idx must detect each case and leave
 * the pipeline as it was. */
#define CONTRACT_FILTER_ID 543

static herr_t
contract_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts, unsigned cd_values[],
                    size_t cd_values_size)
{
    char   how[16] = "";
    size_t len     = sizeof(how);
    size_t u;

    if (H5Zconfig_get_str(config, "break", how, &len) < 0)
        return FAIL;

    if (NULL == cd_values) {
        *cd_nelmts = strcmp(how, "too many") == 0 ? (size_t)H5Z_MAX_CD_NELMTS + 1 : 2;
        return SUCCEED;
    }

    for (u = 0; u < cd_values_size; u++)
        cd_values[u] = 42;
    if (strcmp(how, "larger") == 0)
        *cd_nelmts = 3;
    else if (strcmp(how, "smaller") == 0)
        *cd_nelmts = 1;
    else if (strcmp(how, "flags") == 0)
        *flags |= H5Z_FLAG_REVERSE;
    else if (strcmp(how, "fail") == 0)
        return FAIL;
    return SUCCEED;
}

static size_t
contract_filter_func(unsigned H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
                     const unsigned H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx,
                     hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                     const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                     void H5_ATTR_UNUSED **buf)
{
    return nbytes;
}

static int
test_set_config_contract(void)
{
    static const H5Z_class4_t cls = {
        H5Z_CLASS_T_VERS_4,   /* version         */
        CONTRACT_FILTER_ID,   /* id              */
        1,                    /* encoder_present */
        1,                    /* decoder_present */
        "contract_filter",    /* name            */
        NULL,                 /* can_apply       */
        NULL,                 /* set_local       */
        contract_filter_func, /* filter          */
        0,                    /* feature_flags   */
        contract_set_config,  /* set_config      */
        NULL,                 /* get_config      */
        NULL,                 /* description     */
    };
    static const struct {
        const char *params;
        const char *msg;
    } bad[] = {
        {"break = \"larger\"", "different cd_nelmts on second call"},
        {"break = \"smaller\"", "different cd_nelmts on second call"},
        {"break = \"flags\"", "callback returned invalid flags"},
        {"break = \"too many\"", "exceeds H5Z_MAX_CD_NELMTS"},
        {"break = \"fail\"", "set_config populate call failed"},
    };
    hid_t        dcpl = H5I_INVALID_HID;
    hid_t        orig = H5I_INVALID_HID;
    H5Z_params_t p;
    size_t       u;
    int          modify;

    TESTING("set_config contract violations are rejected");

    if (H5Zregister(&cls) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;

    /* A callback that keeps the contract is accepted */
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "break = \"no\"";
    if (H5Pappend_filter(dcpl, CONTRACT_FILTER_ID, H5Z_FLAG_OPTIONAL, &p) < 0)
        TEST_ERROR;
    if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_OPTIONAL, &p) < 0)
        TEST_ERROR;
    if ((orig = H5Pcopy(dcpl)) < 0)
        TEST_ERROR;

    for (u = 0; u < NELMTS(bad); u++)
        for (modify = 0; modify < 2; modify++) {
            walk_messages_t udata = {bad[u].msg, false, false};
            herr_t          ret;

            p.u.str = bad[u].params;
            H5E_BEGIN_TRY
            {
                ret = modify ? H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_OPTIONAL, &p)
                             : H5Pappend_filter(dcpl, CONTRACT_FILTER_ID, H5Z_FLAG_OPTIONAL, &p);
            }
            H5E_END_TRY
            if (ret >= 0)
                FAIL_PUTS_ERROR("contract violation was accepted");
            if (H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, walk_messages, &udata) < 0)
                TEST_ERROR;
            if (!udata.found)
                FAIL_PUTS_ERROR("failed for another reason");
            if (H5Pequal(dcpl, orig) <= 0)
                FAIL_PUTS_ERROR("the failed call changed the pipeline");
        }

    if (H5Pclose(orig) < 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    if (H5Zunregister(CONTRACT_FILTER_ID) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(orig);
        H5Pclose(dcpl);
        H5Zunregister(CONTRACT_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* 5. canonical_name persists as the pipeline name field after H5Zunregister */
#define PERSIST_FILTER_ID 517

static size_t
persist_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                    const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                    size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                    size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_canonical_name_persistence(void)
{
    static const H5Z_class4_t persist_cls = {
        H5Z_CLASS_T_VERS_4,  /* version         */
        PERSIST_FILTER_ID,   /* id              */
        1,                   /* encoder_present */
        1,                   /* decoder_present */
        "persist_filter",    /* canonical_name  */
        NULL,                /* can_apply       */
        NULL,                /* set_local       */
        persist_filter_func, /* filter         */
        0,                   /* feature_flags */
        NULL,                /* set_config      */
        NULL,                /* get_config      */
        NULL,                /* description     */
    };
    hid_t    dcpl = H5I_INVALID_HID;
    unsigned flags2;
    unsigned cd_out[8];
    size_t   cd_nelmts = 8;
    char     name[64];
    unsigned config;

    TESTING("canonical_name: persists as pipeline name after H5Zunregister");
    if (H5Zregister(&persist_cls) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pappend_filter(dcpl, PERSIST_FILTER_ID, 0, NULL) < 0)
        TEST_ERROR;
    /* Unregister so the only name source is the pipeline name field */
    H5Zunregister(PERSIST_FILTER_ID);
    /* Name should still be "persist_filter" (canonical_name) from the stored pipeline entry */
    if (H5Pget_filter_by_id2(dcpl, PERSIST_FILTER_ID, &flags2, &cd_nelmts, cd_out, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    if (strcmp(name, "persist_filter") != 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        H5Zunregister(PERSIST_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* 6. When a filter has no name and plugin is not loaded, name falls back to decimal ID */
static int
test_name_id_fallback(void)
{
    H5Z_filter_t unregistered_id = 800;
    hid_t        dcpl            = H5I_INVALID_HID;
    unsigned     flags2;
    unsigned     cd_out[8];
    size_t       cd_nelmts = 8;
    char         name[64];
    unsigned     config;
    char         expected[32];

    TESTING("name fallback: unregistered filter returns decimal ID string");
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_filter(dcpl, unregistered_id, H5Z_FLAG_OPTIONAL, 0, NULL) < 0)
        TEST_ERROR;
    cd_nelmts = 8;
    if (H5Pget_filter_by_id2(dcpl, unregistered_id, &flags2, &cd_nelmts, cd_out, sizeof(name), name,
                             &config) < 0)
        TEST_ERROR;
    snprintf(expected, sizeof(expected), "%d", (int)unregistered_id);
    if (strcmp(name, expected) != 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
    }
    H5E_END_TRY
    return -1;
}

/* 7. H5Zregister rejects a name longer than 255 bytes */
#define LONGTITLE_FILTER_ID 518

static size_t
longtitle_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                      const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                      size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                      size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_filter_name_length_limit(void)
{
    /* A 256-byte name (one byte over the 255-byte limit) */
    static const char long_title[257] =
        /* 100 */ "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
                  "AAAAAAAAAA"
                  /* 100 */ "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
                  "AAAAAAAAAAAAAAAAAAAA"
                  /*  56 */ "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"; /* 256 'A's + NUL */
    H5Z_class4_t long_cls = {
        H5Z_CLASS_T_VERS_4,    /* version         */
        LONGTITLE_FILTER_ID,   /* id              */
        1,                     /* encoder_present */
        1,                     /* decoder_present */
        long_title,            /* name            */
        NULL,                  /* can_apply       */
        NULL,                  /* set_local       */
        longtitle_filter_func, /* filter          */
        0,                     /* feature_flags */
        NULL,                  /* set_config      */
        NULL,                  /* get_config      */
        NULL,                  /* description     */
    };
    herr_t ret;

    TESTING("H5Zregister: name > 255 bytes is rejected");
    H5E_BEGIN_TRY
    {
        ret = H5Zregister(&long_cls);
    }
    H5E_END_TRY
    if (ret >= 0) {
        H5Zunregister(LONGTITLE_FILTER_ID);
        TEST_ERROR;
    }
    PASSED();

    TESTING("H5Zregister: name syntax is enforced");
    {
        static const char *const bad[] = {
            "",                 /* empty                                  */
            "has space",        /* whitespace                             */
            "semi;colon",       /* the reserved pipeline separator        */
            "quote\"mark",      /* would need escaping in tool output     */
            "brace{}",          /* TOML inline-table delimiters           */
            "comma,sep",        /* the parameter-string separator         */
            "new\nline",        /* would corrupt line-oriented tool output*/
            "tab\there",        /* likewise                               */
            "nonascii\xc3\xa9", /* UTF-8 e-acute: outside the declared class */
            "slash/path",       /* path-like, unsafe as an identifier     */
            "equals=sign",      /* the key/value separator                */
            "0",                /* must start with a letter: a decimal ID */
            "32000",            /* likewise                               */
            "9lives",           /* likewise                               */
            "_lead",            /* likewise                               */
            "-lead",            /* likewise                               */
            ".lead",            /* likewise                               */
            "deflate",          /* reserved library filter names, even in */
            "szip",             /*   builds without those filters         */
            "scaleoffset",      /*                                        */
        };
        static const char *const good[] = {
            "zfp", "not-deflate", "blosc2.lz4", "my_filter-2", "A", "a0", "aA0_.-",
        };
        size_t i;

        for (i = 0; i < sizeof(bad) / sizeof(bad[0]); i++) {
            H5Z_class4_t c = {H5Z_CLASS_T_VERS_4,
                              LONGTITLE_FILTER_ID,
                              1,
                              1,
                              bad[i],
                              NULL,
                              NULL,
                              longtitle_filter_func,
                              0,
                              NULL,
                              NULL,
                              NULL};
            H5E_BEGIN_TRY
            {
                ret = H5Zregister(&c);
            }
            H5E_END_TRY
            if (ret >= 0) {
                fprintf(stderr, "\n   accepted invalid name \"%s\"\n", bad[i]);
                H5Zunregister(LONGTITLE_FILTER_ID);
                TEST_ERROR;
            }
        }

        for (i = 0; i < sizeof(good) / sizeof(good[0]); i++) {
            H5Z_class4_t c = {H5Z_CLASS_T_VERS_4,
                              LONGTITLE_FILTER_ID,
                              1,
                              1,
                              good[i],
                              NULL,
                              NULL,
                              longtitle_filter_func,
                              0,
                              NULL,
                              NULL,
                              NULL};
            if (H5Zregister(&c) < 0) {
                fprintf(stderr, "\n   rejected valid name \"%s\"\n", good[i]);
                TEST_ERROR;
            }
            if (H5Zunregister(LONGTITLE_FILTER_ID) < 0)
                TEST_ERROR;
        }
    }
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Zunregister(LONGTITLE_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Class4 filter names must be unique
 * ---------------------------------------------------------------------- */
#define UNIQUENAME_FILTER_ID_A 536
#define UNIQUENAME_FILTER_ID_B 537

static int
test_filter_name_uniqueness(void)
{
    H5Z_class4_t cls_a = {H5Z_CLASS_T_VERS_4,
                          UNIQUENAME_FILTER_ID_A,
                          1,
                          1,
                          "test-unique-name",
                          NULL,
                          NULL,
                          longtitle_filter_func,
                          0,
                          NULL,
                          NULL,
                          NULL};
    H5Z_class4_t cls_b = {H5Z_CLASS_T_VERS_4,
                          UNIQUENAME_FILTER_ID_B,
                          1,
                          1,
                          "test-unique-name",
                          NULL,
                          NULL,
                          longtitle_filter_func,
                          0,
                          NULL,
                          NULL,
                          NULL};
    herr_t       ret;

    TESTING("H5Zregister: name collision across different filter ids is rejected");

    if (H5Zregister(&cls_a) < 0)
        TEST_ERROR;

    /* A different id claiming the same name must fail */
    H5E_BEGIN_TRY
    {
        ret = H5Zregister(&cls_b);
    }
    H5E_END_TRY
    if (ret >= 0) {
        H5Zunregister(UNIQUENAME_FILTER_ID_A);
        H5Zunregister(UNIQUENAME_FILTER_ID_B);
        TEST_ERROR;
    }

    /* Re-registering the same id and name is allowed */
    if (H5Zregister(&cls_a) < 0) {
        H5Zunregister(UNIQUENAME_FILTER_ID_A);
        TEST_ERROR;
    }

    /* Once A is gone, B may take the name */
    if (H5Zunregister(UNIQUENAME_FILTER_ID_A) < 0)
        TEST_ERROR;
    if (H5Zregister(&cls_b) < 0)
        TEST_ERROR;
    if (H5Zunregister(UNIQUENAME_FILTER_ID_B) < 0)
        TEST_ERROR;

    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Zunregister(UNIQUENAME_FILTER_ID_A);
        H5Zunregister(UNIQUENAME_FILTER_ID_B);
    }
    H5E_END_TRY
    return -1;
}

/* 8. H5Pappend_filter rejects a param string longer than H5Z_CONFIG_STRING_MAX */
static int
test_config_string_max(void)
{
    hid_t  dcpl    = H5I_INVALID_HID;
    char  *big_str = NULL;
    herr_t ret;

    TESTING("H5Pappend_filter: param string > H5Z_CONFIG_STRING_MAX is rejected");
    /* Build a string one byte over the limit */
    if (NULL == (big_str = (char *)malloc(H5Z_CONFIG_STRING_MAX + 2)))
        TEST_ERROR;
    memset(big_str, 'x', H5Z_CONFIG_STRING_MAX + 1);
    big_str[H5Z_CONFIG_STRING_MAX + 1] = '\0';

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    H5E_BEGIN_TRY
    {
        H5Z_params_t _p;
        _p.type  = H5Z_PARAMS_STRING;
        _p.u.str = big_str;
        ret      = H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    free(big_str);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
    }
    H5E_END_TRY
    free(big_str);
    return -1;
}

/* 8b. H5Pappend_filter accepts a param string of exactly H5Z_CONFIG_STRING_MAX bytes */
static int
test_config_string_max_boundary(void)
{
    hid_t      dcpl       = H5I_INVALID_HID;
    char      *ok_str     = NULL;
    const char prefix[]   = "level = 6";
    size_t     prefix_len = sizeof(prefix) - 1;
    herr_t     ret;
    htri_t     deflate_avail;

    TESTING("H5Pappend_filter: param string == H5Z_CONFIG_STRING_MAX is accepted");
    /* Deflate (zlib) required as the test filter - skip if not compiled in */
    if ((deflate_avail = H5Zfilter_avail(H5Z_FILTER_DEFLATE)) < 0)
        TEST_ERROR;
    if (!deflate_avail) {
        SKIPPED();
        return 0;
    }
    if (NULL == (ok_str = (char *)malloc(H5Z_CONFIG_STRING_MAX + 1)))
        TEST_ERROR;
    /* Valid TOML string of exactly H5Z_CONFIG_STRING_MAX bytes:
     * "level = 6" followed by trailing spaces (valid in TOML). */
    memcpy(ok_str, prefix, prefix_len);
    memset(ok_str + prefix_len, ' ', H5Z_CONFIG_STRING_MAX - prefix_len);
    ok_str[H5Z_CONFIG_STRING_MAX] = '\0';

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p;
        _p.type  = H5Z_PARAMS_STRING;
        _p.u.str = ok_str;
        ret      = H5Pappend_filter(dcpl, H5Z_FILTER_DEFLATE, 0, &_p);
    }
    if (ret < 0)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    free(ok_str);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
    }
    H5E_END_TRY
    free(ok_str);
    return -1;
}

/* 10. set_config and get_config are invoked and their output is consistent */
#define CALLBACK_FILTER_ID 519

static int     callback_set_called = 0;
static int64_t callback_stored_val = 0;

static herr_t
callback_set_config(const H5Z_config_t *config, unsigned *flags, size_t *cd_nelmts, unsigned cd_values[],
                    size_t cd_values_size)
{
    int64_t v = 0;
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)cd_values_size;
    callback_set_called = 1;
    H5Zconfig_get_int(config, "beta", &v);
    callback_stored_val = v;
    return 0;
}

static herr_t
callback_get_config(unsigned flags, size_t cd_nelmts, const unsigned cd_values[], char *buf, size_t *buf_size)
{
    size_t needed;
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    needed = (size_t)snprintf(NULL, 0, "beta = %" PRId64, callback_stored_val) + 1;
    if (buf_size)
        *buf_size = needed;
    if (buf)
        snprintf(buf, needed, "beta = %" PRId64, callback_stored_val);
    return 0;
}

static size_t
callback_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                     const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                     size_t H5_ATTR_UNUSED ndims, const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes,
                     size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;
    return nbytes;
}

static int
test_set_get_config_callbacks(void)
{
    static const H5Z_class4_t cb_cls = {
        H5Z_CLASS_T_VERS_4,   /* version         */
        CALLBACK_FILTER_ID,   /* id              */
        1,                    /* encoder_present */
        1,                    /* decoder_present */
        "callback_filter",    /* canonical_name  */
        NULL,                 /* can_apply       */
        NULL,                 /* set_local       */
        callback_filter_func, /* filter          */
        0,                    /* feature_flags */
        callback_set_config,  /* set_config      */
        callback_get_config,  /* get_config      */
        NULL,                 /* description     */
    };
    hid_t  dcpl = H5I_INVALID_HID;
    char   pbuf[256];
    size_t plen = 0;

    TESTING("set_config and get_config callbacks are invoked and output is consistent");
    if (H5Zregister(&cb_cls) < 0)
        TEST_ERROR;
    callback_set_called = 0;
    callback_stored_val = 0;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    {
        H5Z_params_t _p = H5Z_PARAMS_STR("beta=42");
        if (H5Pappend_filter(dcpl, CALLBACK_FILTER_ID, 0, &_p) < 0)
            TEST_ERROR;
    }
    if (callback_set_called == 0)
        TEST_ERROR;
    if (callback_stored_val != 42)
        TEST_ERROR;
    /* get_config should produce "beta = 42" */
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strstr(pbuf, "beta") == NULL)
        TEST_ERROR;
    if (strstr(pbuf, "42") == NULL)
        TEST_ERROR;
    H5Pclose(dcpl);
    dcpl = H5I_INVALID_HID;
    H5Zunregister(CALLBACK_FILTER_ID);
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        H5Zunregister(CALLBACK_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Zget_filter_class_info: registry-level info incl. name + description
 * ---------------------------------------------------------------------- */
#define CLASSINFO_FILTER_ID 538
#define CTXBAD_FILTER_ID    542

static int
test_filter_class_info(void)
{
    H5Z_class_info_t info;
    char            *name = NULL;
    char            *desc = NULL;
    herr_t           ret;

#define RESET_INFO()                                                                                         \
    do {                                                                                                     \
        memset(&info, 0xAA, sizeof(info));                                                                   \
        info.version = H5Z_CLASS_INFO_VERSION;                                                               \
    } while (0)

    TESTING("H5Zget_filter_class_info: deflate built-in (name + description)");
#ifdef H5_HAVE_FILTER_DEFLATE
    RESET_INFO();
    if (H5Zget_filter_class_info(H5Z_FILTER_DEFLATE, &info) < 0)
        TEST_ERROR;
    if (info.version != H5Z_CLASS_INFO_VERSION || info.id != H5Z_FILTER_DEFLATE)
        TEST_ERROR;
    if ((info.config_flags & H5Z_FILTER_CONFIG_ENCODE_ENABLED) == 0)
        TEST_ERROR;
    if ((info.config_flags & H5Z_FILTER_CONFIG_DECODE_ENABLED) == 0)
        TEST_ERROR;
    if (info.name == NULL || strcmp(info.name, "deflate") != 0)
        TEST_ERROR;
    if (info.description == NULL || strstr(info.description, "Deflate") == NULL)
        TEST_ERROR;
    PASSED();
#else
    SKIPPED();
    puts("    deflate filter not built");
#endif

    TESTING("H5Zget_filter_class_info: scaleoffset built-in (name + description)");
    RESET_INFO();
    if (H5Zget_filter_class_info(H5Z_FILTER_SCALEOFFSET, &info) < 0)
        TEST_ERROR;
    if (info.id != H5Z_FILTER_SCALEOFFSET)
        TEST_ERROR;
    if (info.name == NULL || strcmp(info.name, "scaleoffset") != 0)
        TEST_ERROR;
    if (info.description == NULL || strstr(info.description, "Scale+offset") == NULL)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zget_filter_class_info: shuffle built-in (name)");
    RESET_INFO();
    if (H5Zget_filter_class_info(H5Z_FILTER_SHUFFLE, &info) < 0)
        TEST_ERROR;
    if (info.id != H5Z_FILTER_SHUFFLE)
        TEST_ERROR;
    if (info.name == NULL || strcmp(info.name, "shuffle") != 0)
        TEST_ERROR;
    if (info.description == NULL)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zget_filter_class_info: NULL info pointer rejected");
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info(H5Z_FILTER_SHUFFLE, NULL);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zget_filter_class_info: unset or unknown version rejected");
    memset(&info, 0, sizeof(info));
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info(H5Z_FILTER_SHUFFLE, &info);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    info.version = H5Z_CLASS_INFO_VERSION + 1;
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info(H5Z_FILTER_SHUFFLE, &info);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zget_filter_class_info: out-of-range and unknown filter IDs fail");
    RESET_INFO();
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info((H5Z_filter_t)-1, &info);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    RESET_INFO();
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info((H5Z_filter_t)(H5Z_FILTER_MAX + 1), &info);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    RESET_INFO();
    H5E_BEGIN_TRY
    {
        ret = H5Zget_filter_class_info((H5Z_filter_t)0x6FFE /*unregistered*/, &info);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    PASSED();

    TESTING("H5Zregister: name and description are copied; class info reports them");
    {
        H5Z_class4_t c = {H5Z_CLASS_T_VERS_4,    CLASSINFO_FILTER_ID,        1,    0,    NULL, NULL, NULL,
                          longtitle_filter_func, H5Z_FEAT_FILTER_THREADSAFE, NULL, NULL, NULL};

        /* Heap strings, freed and overwritten right after registering */
        if (NULL == (name = strdup("classinfo-test")) || NULL == (desc = strdup("Class info test filter")))
            TEST_ERROR;
        c.name        = name;
        c.description = desc;
        if (H5Zregister(&c) < 0)
            TEST_ERROR;
        memset(name, 'X', strlen(name));
        memset(desc, 'X', strlen(desc));
        free(name);
        free(desc);
        name = desc = NULL;

        RESET_INFO();
        if (H5Zget_filter_class_info(CLASSINFO_FILTER_ID, &info) < 0)
            TEST_ERROR;
        if (info.name == NULL || strcmp(info.name, "classinfo-test") != 0)
            TEST_ERROR;
        if (info.description == NULL || strcmp(info.description, "Class info test filter") != 0)
            TEST_ERROR;
        if (info.feature_flags != H5Z_FEAT_FILTER_THREADSAFE)
            TEST_ERROR;
        if (info.config_flags != H5Z_FILTER_CONFIG_ENCODE_ENABLED)
            TEST_ERROR;

        /* Registering another class4 filter compares names with the copy */
        c.id   = UNIQUENAME_FILTER_ID_A;
        c.name = "classinfo-test";
        H5E_BEGIN_TRY
        {
            ret = H5Zregister(&c);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;

        if (H5Zunregister(CLASSINFO_FILTER_ID) < 0)
            TEST_ERROR;
        RESET_INFO();
        H5E_BEGIN_TRY
        {
            ret = H5Zget_filter_class_info(CLASSINFO_FILTER_ID, &info);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
    }
    PASSED();

    TESTING("H5Zregister: H5Z_FEAT_FILTER_CONFIG with NO_H5_CALLS is rejected");
    {
        H5Z_class4_t c = {H5Z_CLASS_T_VERS_4,
                          CTXBAD_FILTER_ID,
                          1,
                          1,
                          "ctx_bad_filter",
                          NULL,
                          NULL,
                          longtitle_filter_func,
                          H5Z_FEAT_FILTER_CONFIG | H5Z_FEAT_FILTER_NO_H5_CALLS,
                          NULL,
                          NULL,
                          NULL};

        H5E_BEGIN_TRY
        {
            ret = H5Zregister(&c);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
    }
    PASSED();

#undef RESET_INFO
    return 0;

error:
    free(name);
    free(desc);
    H5E_BEGIN_TRY
    {
        H5Zunregister(CLASSINFO_FILTER_ID);
        H5Zunregister(UNIQUENAME_FILTER_ID_A);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Z_func2_t receives the right dxpl_id, ndims and scaled
 * ---------------------------------------------------------------------- */

#define CTXPASS_FILTER_ID 520
#define CTXPASS_NCHUNKS   4 /* 2x2 chunk grid in an 8x8/4x4 dataset */

typedef struct {
    hid_t  expected_dxpl;
    size_t count;
    bool   dxpl_ok;
    bool   ndims_ok;
    bool   scaled_ok;
    bool   scaled_seen[2][2]; /* [row_chunk][col_chunk] */
    bool   ctx_null_seen;     /* the library must always pass a context */
    bool   config_seen;       /* a filter without H5Z_FEAT_FILTER_CONFIG gets none */
} ctxpass_state_t;

static ctxpass_state_t g_ctxpass;

static size_t
ctxpass_filter_cb(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                  const H5Z_filter_ctx_t *ctx, hid_t dxpl_id, size_t ndims, const hsize_t *scaled,
                  size_t nbytes, size_t *buf_size, void **buf)
{
    (void)flags;
    (void)cd_nelmts;
    (void)cd_values;
    (void)buf_size;
    (void)buf;

    g_ctxpass.count++;

    if (ctx == NULL)
        g_ctxpass.ctx_null_seen = true;
    else if (H5Zctx_get_config(ctx) != NULL)
        g_ctxpass.config_seen = true;

    if (dxpl_id != g_ctxpass.expected_dxpl)
        g_ctxpass.dxpl_ok = false;

    if (ndims != 2)
        g_ctxpass.ndims_ok = false;

    if (scaled == NULL || scaled[0] > 1 || scaled[1] > 1)
        g_ctxpass.scaled_ok = false;
    else
        g_ctxpass.scaled_seen[scaled[0]][scaled[1]] = true;

    return nbytes; /* pass-through */
}

static const H5Z_class4_t ctxpass_cls = {
    H5Z_CLASS_T_VERS_4,
    CTXPASS_FILTER_ID,
    1,
    1,
    "test_ctxpass_filter",
    NULL,
    NULL,
    ctxpass_filter_cb,
    0,
    NULL,
    NULL,
    NULL,
};

static int
check_ctxpass_state(void)
{
    if (g_ctxpass.count != CTXPASS_NCHUNKS)
        return -1;
    if (g_ctxpass.ctx_null_seen || g_ctxpass.config_seen)
        return -1;
    if (!g_ctxpass.dxpl_ok)
        return -1;
    if (!g_ctxpass.ndims_ok)
        return -1;
    if (!g_ctxpass.scaled_ok)
        return -1;
    if (!g_ctxpass.scaled_seen[0][0] || !g_ctxpass.scaled_seen[0][1] || !g_ctxpass.scaled_seen[1][0] ||
        !g_ctxpass.scaled_seen[1][1])
        return -1;
    return 0;
}

static int
test_filter2_context_passthrough(hid_t file)
{
    /* 8x8 dataset, 4x4 chunks.  The chunk cache is disabled so the filter
     * runs inside H5Dwrite/H5Dread with their dxpl. */
    static const hsize_t dims[2]   = {8, 8};
    static const hsize_t chunks[2] = {4, 4};
    hid_t                dxpl      = H5I_INVALID_HID;
    hid_t                dapl      = H5I_INVALID_HID;
    hid_t                dcpl      = H5I_INVALID_HID;
    hid_t                sid       = H5I_INVALID_HID;
    hid_t                dset      = H5I_INVALID_HID;
    int                  wbuf[8 * 8], rbuf[8 * 8];

    for (int i = 0; i < 64; i++)
        wbuf[i] = i;

    if (H5Zregister(&ctxpass_cls) < 0)
        TEST_ERROR;

    if ((dxpl = H5Pcreate(H5P_DATASET_XFER)) < 0)
        TEST_ERROR;

    if ((dapl = H5Pcreate(H5P_DATASET_ACCESS)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk_cache(dapl, 0, H5D_CHUNK_CACHE_NBYTES_DEFAULT, H5D_CHUNK_CACHE_W0_DEFAULT) < 0)
        TEST_ERROR;

    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk(dcpl, 2, chunks) < 0)
        TEST_ERROR;
    if (H5Pset_filter(dcpl, CTXPASS_FILTER_ID, H5Z_FLAG_MANDATORY, 0, NULL) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "ctxpass_dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, dapl)) < 0)
        TEST_ERROR;

    TESTING("filter2 context passthrough: dxpl_id/ndims/scaled on write");

    memset(&g_ctxpass, 0, sizeof(g_ctxpass));
    g_ctxpass.expected_dxpl = dxpl;
    g_ctxpass.dxpl_ok       = true;
    g_ctxpass.ndims_ok      = true;
    g_ctxpass.scaled_ok     = true;

    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, dxpl, wbuf) < 0)
        TEST_ERROR;
    if (check_ctxpass_state() < 0)
        TEST_ERROR;

    PASSED();

    TESTING("filter2 context passthrough: dxpl_id/ndims/scaled on read");

    memset(&g_ctxpass, 0, sizeof(g_ctxpass));
    g_ctxpass.expected_dxpl = dxpl;
    g_ctxpass.dxpl_ok       = true;
    g_ctxpass.ndims_ok      = true;
    g_ctxpass.scaled_ok     = true;

    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, dxpl, rbuf) < 0)
        TEST_ERROR;

    for (int i = 0; i < 64; i++)
        if (rbuf[i] != wbuf[i])
            TEST_ERROR;
    if (check_ctxpass_state() < 0)
        TEST_ERROR;

    PASSED();

    H5Dclose(dset);
    H5Pclose(dcpl);
    H5Pclose(dapl);
    H5Sclose(sid);
    H5Pclose(dxpl);
    H5Zunregister(CTXPASS_FILTER_ID);
    return 0;

error:
    H5E_BEGIN_TRY
    {
        if (dset != H5I_INVALID_HID)
            H5Dclose(dset);
        if (dcpl != H5I_INVALID_HID)
            H5Pclose(dcpl);
        if (dapl != H5I_INVALID_HID)
            H5Pclose(dapl);
        if (sid != H5I_INVALID_HID)
            H5Sclose(sid);
        if (dxpl != H5I_INVALID_HID)
            H5Pclose(dxpl);
        H5Zunregister(CTXPASS_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Configuration strings held in property lists
 *
 * get_config adds spaces ("level = N"), so its output can be told apart from
 * a stored "level=N".
 * ---------------------------------------------------------------------- */

#define CFGSTR_FILTER_ID 531

static herr_t
cfgstr_set_config(const H5Z_config_t *config, unsigned H5_ATTR_UNUSED *flags, size_t *cd_nelmts,
                  unsigned cd_values[], size_t cd_values_size)
{
    int64_t level = 0;

    *cd_nelmts = 1;
    if (cd_values && cd_values_size >= 1) {
        H5Zconfig_get_int(config, "level", &level);
        cd_values[0] = (unsigned)level;
    }
    return SUCCEED;
}

static herr_t
cfgstr_get_config(unsigned H5_ATTR_UNUSED flags, size_t cd_nelmts, const unsigned cd_values[], char *buf,
                  size_t *buf_size)
{
    unsigned level  = (cd_nelmts >= 1) ? cd_values[0] : 0;
    size_t   needed = (size_t)snprintf(NULL, 0, "level = %u", level) + 1;

    if (buf_size)
        *buf_size = needed;
    if (buf)
        snprintf(buf, needed, "level = %u", level);
    return SUCCEED;
}

static size_t
cfgstr_filter_func(unsigned int H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
                   const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx,
                   hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                   const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                   void H5_ATTR_UNUSED **buf)
{
    return nbytes; /* pass-through */
}

static const H5Z_class4_t cfgstr_cls = {
    H5Z_CLASS_T_VERS_4, /* version         */
    CFGSTR_FILTER_ID,   /* id              */
    1,                  /* encoder_present */
    1,                  /* decoder_present */
    "cfgstr_filter",    /* name            */
    NULL,               /* can_apply       */
    NULL,               /* set_local       */
    cfgstr_filter_func, /* filter          */
    0,                  /* feature_flags */
    cfgstr_set_config,  /* set_config      */
    cfgstr_get_config,  /* get_config      */
    NULL,               /* description     */
};

/* Build a chunked, filter-configured DCPL from a parameter string */
static hid_t
cfgstr_make_dcpl(const char *params)
{
    hid_t        dcpl     = H5I_INVALID_HID;
    hsize_t      chunk[2] = {4, 4};
    H5Z_params_t p;

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        return H5I_INVALID_HID;
    if (H5Pset_chunk(dcpl, 2, chunk) < 0)
        goto error;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = params;
    if (H5Pappend_filter(dcpl, CFGSTR_FILTER_ID, 0, &p) < 0)
        goto error;
    return dcpl;
error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
    }
    H5E_END_TRY
    return H5I_INVALID_HID;
}

/* Fetch filter IDX's parameter string from a DCPL into buf */
static herr_t
cfgstr_get_params(hid_t dcpl, unsigned idx, char *buf, size_t buf_size)
{
    size_t len = 0;

    if (H5Pget_filter_params_by_idx(dcpl, idx, buf, buf_size, &len) < 0)
        return FAIL;
    return SUCCEED;
}

static int
test_config_string_plist(hid_t fapl)
{
    hid_t   file = H5I_INVALID_HID, sid = H5I_INVALID_HID, dcpl = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    hid_t   dcpl_out = H5I_INVALID_HID, dcpl_dec = H5I_INVALID_HID, dcpl_cpy = H5I_INVALID_HID;
    hsize_t dims[2] = {8, 8};
    char    filename[1024];
    char    pbuf[H5Z_CONFIG_STRING_MAX + 1];
    void   *enc_buf  = NULL;
    size_t  enc_size = 0;

    if (H5Zregister(&cfgstr_cls) < 0)
        TEST_ERROR;
    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    h5_fixname(FILENAME[1], fapl, filename, sizeof(filename));

    /* The stored string is returned as given, not the get_config form */
    TESTING("config string: stored in the DCPL and returned as given");
    if ((dcpl = cfgstr_make_dcpl("level=7")) < 0)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=7") != 0)
        TEST_ERROR;
    PASSED();

    /* H5Pcopy carries the string; closing either copy leaves the other intact */
    TESTING("config string: survives H5Pcopy");
    if ((dcpl_cpy = H5Pcopy(dcpl)) < 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    if (cfgstr_get_params(dcpl_cpy, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=7") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_cpy) < 0)
        TEST_ERROR;
    dcpl_cpy = H5I_INVALID_HID;
    PASSED();

    /* H5Pmodify_filter replaces cd_values and clears the stored string */
    TESTING("config string: H5Pmodify_filter clears the stored string");
    if ((dcpl = cfgstr_make_dcpl("level=3")) < 0)
        TEST_ERROR;
    {
        unsigned cd[1] = {8};
        if (H5Pmodify_filter(dcpl, CFGSTR_FILTER_ID, 0, 1, cd) < 0)
            TEST_ERROR;
    }
    if (cfgstr_get_params(dcpl, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level = 8") != 0) /* get_config of new cd_values, not "level=3" */
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* H5Pencode/H5Pdecode carries the string, next to a filter without one */
    TESTING("config string: survives H5Pencode/H5Pdecode");
    if ((dcpl = cfgstr_make_dcpl("level=9")) < 0)
        TEST_ERROR;
    if (H5Pset_shuffle(dcpl) < 0)
        TEST_ERROR;
    if (H5Pencode2(dcpl, NULL, &enc_size, H5P_DEFAULT) < 0)
        TEST_ERROR;
    if (NULL == (enc_buf = malloc(enc_size)))
        TEST_ERROR;
    if (H5Pencode2(dcpl, enc_buf, &enc_size, H5P_DEFAULT) < 0)
        TEST_ERROR;
    if ((dcpl_dec = H5Pdecode(enc_buf)) < 0)
        TEST_ERROR;
    if (H5Pget_nfilters(dcpl_dec) != 2)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_dec, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=9") != 0)
        TEST_ERROR;
    /* Shuffle has no stored string and no get_config: cd_values listing */
    if (cfgstr_get_params(dcpl_dec, 1, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strncmp(pbuf, "level", 5) == 0)
        TEST_ERROR;
    /* Includes the recorded name, which is too long for the name slot */
    if (H5Pequal(dcpl, dcpl_dec) <= 0)
        TEST_ERROR;
    free(enc_buf);
    enc_buf = NULL;
    if (H5Pclose(dcpl_dec) < 0 || H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl_dec = dcpl = H5I_INVALID_HID;
    PASSED();

    /* A pipeline without strings encodes to the same size as one built with
     * H5Pset_filter: the base encoding, readable by earlier releases */
    TESTING("config string: pipeline without strings keeps the base encoding");
    {
        hid_t    dcpl_raw = H5I_INVALID_HID;
        size_t   raw_size = 0, str_size = 0;
        unsigned cd[1]    = {4};
        hsize_t  chunk[2] = {4, 4};

        if ((dcpl_raw = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pset_chunk(dcpl_raw, 2, chunk) < 0)
            TEST_ERROR;
        if (H5Pset_filter(dcpl_raw, CFGSTR_FILTER_ID, 0, 1, cd) < 0)
            TEST_ERROR;
        if (H5Pencode2(dcpl_raw, NULL, &raw_size, H5P_DEFAULT) < 0)
            TEST_ERROR;
        if (H5Pclose(dcpl_raw) < 0)
            TEST_ERROR;

        /* Same filter through the string API, then the string cleared */
        if ((dcpl = cfgstr_make_dcpl("level=4")) < 0)
            TEST_ERROR;
        if (H5Pencode2(dcpl, NULL, &str_size, H5P_DEFAULT) < 0)
            TEST_ERROR;
        /* marker + version + has_config + length size + length + "level=4",
         * plus the canonical name H5Pappend_filter records */
        if (str_size <= raw_size)
            TEST_ERROR;
        if (H5Pmodify_filter(dcpl, CFGSTR_FILTER_ID, 0, 1, cd) < 0)
            TEST_ERROR;
        if (H5Pencode2(dcpl, NULL, &str_size, H5P_DEFAULT) < 0)
            TEST_ERROR;
        /* Only the name slot differs from the H5Pset_filter encoding */
        if (str_size != raw_size + 12)
            TEST_ERROR;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
    }
    PASSED();

    /* The string is written to the file, so a reopened dataset returns it
     * rather than get_config's output */
    TESTING("config string: written to the file; reopen returns the stored string");
    if ((dcpl = cfgstr_make_dcpl("level=7")) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;

    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_out, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=7") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = H5I_INVALID_HID;
    PASSED();

    if (H5Sclose(sid) < 0)
        TEST_ERROR;
    if (H5Zunregister(CFGSTR_FILTER_ID) < 0)
        TEST_ERROR;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_cpy);
        H5Pclose(dcpl_out);
        H5Pclose(dcpl_dec);
        H5Dclose(dset);
        H5Sclose(sid);
        H5Fclose(file);
        H5Zunregister(CFGSTR_FILTER_ID);
    }
    H5E_END_TRY
    free(enc_buf);
    return -1;
}

/* -----------------------------------------------------------------------
 * Configuration strings in the file: filter pipeline message version 3
 * ---------------------------------------------------------------------- */

/* H5Ewalk2 callback: set *udata when an entry has minor code H5E_BADRANGE */
static herr_t
cfgstr_find_badrange_cb(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err_desc, void *udata)
{
    if (err_desc->min_num == H5E_BADRANGE)
        *(bool *)udata = true;
    return 0;
}

/* True if the default error stack holds an H5E_BADRANGE entry */
static bool
cfgstr_stack_has_badrange(void)
{
    bool found = false;

    if (H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, cfgstr_find_badrange_cb, &found) < 0)
        return false;
    return found;
}

static int
test_config_string_ondisk(hid_t fapl)
{
    hid_t   file = H5I_INVALID_HID, sid = H5I_INVALID_HID, dcpl = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    hid_t   dcpl_out = H5I_INVALID_HID, fapl_dg = H5I_INVALID_HID, fapl_hi = H5I_INVALID_HID;
    hid_t   file2   = H5I_INVALID_HID;
    hsize_t dims[2] = {8, 8};
    char    filename[1024], filename2[1024];
    char    pbuf[H5Z_CONFIG_STRING_MAX + 1];
    bool    badrange = false;

    if (H5Zregister(&cfgstr_cls) < 0)
        TEST_ERROR;
    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    h5_fixname(FILENAME[1], fapl, filename, sizeof(filename));
    h5_fixname(FILENAME[2], fapl, filename2, sizeof(filename2));

    /* A file access property list whose high bound does not admit a version 3
     * pipeline message */
    if ((fapl_dg = H5Pcopy(fapl)) < 0)
        TEST_ERROR;
    if (H5Pset_libver_bounds(fapl_dg, H5F_LIBVER_EARLIEST, H5F_LIBVER_V200) < 0)
        TEST_ERROR;

    /* --- The string is recovered from the file without the plugin --- */
    TESTING("config string: on-disk round-trip without the plugin");
    if ((dcpl = cfgstr_make_dcpl("level=7")) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;

    /* Drop the plugin: the only remaining source is the stored string */
    if (H5Zunregister(CFGSTR_FILTER_ID) < 0)
        TEST_ERROR;
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_out, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=7") != 0) /* as given, not the "level = 7" get_config form */
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = H5I_INVALID_HID;
    if (H5Zregister(&cfgstr_cls) < 0)
        TEST_ERROR;
    PASSED();

    /* --- H5Ocopy carries the stored string to another file --- */
    TESTING("config string: survives H5Ocopy to another file");
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((file2 = H5Fcreate(filename2, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if (H5Ocopy(file, "dset", file2, "dset_copy", H5P_DEFAULT, H5P_DEFAULT) < 0)
        TEST_ERROR;
    if (H5Fclose(file2) < 0)
        TEST_ERROR;
    file2 = H5I_INVALID_HID;
    if ((file2 = H5Fopen(filename2, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file2, "dset_copy", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_out, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level=7") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file2) < 0)
        TEST_ERROR;
    dcpl_out = dset = file2 = H5I_INVALID_HID;

    /* Copying into a file whose high bound is below V300 fails */
    if ((file2 = H5Fcreate(filename2, H5F_ACC_TRUNC, H5P_DEFAULT, fapl_dg)) < 0)
        TEST_ERROR;
    badrange = false;
    H5E_BEGIN_TRY
    {
        if (H5Ocopy(file, "dset", file2, "dset_copy", H5P_DEFAULT, H5P_DEFAULT) < 0)
            badrange = cfgstr_stack_has_badrange();
        else
            badrange = false;
    }
    H5E_END_TRY
    if (!badrange)
        TEST_ERROR;
    if (H5Lexists(file2, "dset_copy", H5P_DEFAULT) != 0)
        TEST_ERROR;
    if (H5Fclose(file2) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    file2 = file = H5I_INVALID_HID;
    PASSED();

    /* --- A high bound below V300 rejects a string-carrying pipeline rather
     *     than writing it without the string --- */
    TESTING("config string: H5Dcreate fails when the high bound is below V300");
    if ((dcpl = cfgstr_make_dcpl("level=5")) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl_dg)) < 0)
        TEST_ERROR;
    badrange = false;
    H5E_BEGIN_TRY
    {
        dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT);
        if (dset < 0)
            badrange = cfgstr_stack_has_badrange();
    }
    H5E_END_TRY
    if (dset >= 0 || !badrange)
        TEST_ERROR;
    dset     = H5I_INVALID_HID;
    badrange = false;
    H5E_BEGIN_TRY
    {
        dset = H5Dcreate_anon(file, H5T_NATIVE_INT, sid, dcpl, H5P_DEFAULT);
        if (dset < 0)
            badrange = cfgstr_stack_has_badrange();
    }
    H5E_END_TRY
    if (dset >= 0 || !badrange)
        TEST_ERROR;
    dset = H5I_INVALID_HID;
    if (H5Lexists(file, "dset", H5P_DEFAULT) != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;

    /* The same filter without a string (raw cd_values) is unaffected by the
     * bound, and the reopened dataset falls back to get_config */
    {
        hsize_t  chunk[2] = {4, 4};
        unsigned cd[1]    = {5};

        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pset_chunk(dcpl, 2, chunk) < 0)
            TEST_ERROR;
        if (H5Pset_filter(dcpl, CFGSTR_FILTER_ID, 0, 1, cd) < 0)
            TEST_ERROR;
    }
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl_dg)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_out, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level = 5") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = H5I_INVALID_HID;
    PASSED();

    /* --- A low bound of V300 writes version 3 even without strings --- */
    TESTING("config string: version 3 message without strings (low bound V300)");
    if ((fapl_hi = H5Pcopy(fapl)) < 0)
        TEST_ERROR;
    if (H5Pset_libver_bounds(fapl_hi, H5F_LIBVER_V300, H5F_LIBVER_LATEST) < 0)
        TEST_ERROR;
    {
        hsize_t  chunk[2] = {4, 4};
        unsigned cd[1]    = {6};

        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            TEST_ERROR;
        if (H5Pset_chunk(dcpl, 2, chunk) < 0)
            TEST_ERROR;
        if (H5Pset_filter(dcpl, CFGSTR_FILTER_ID, 0, 1, cd) < 0)
            TEST_ERROR;
        if (H5Pset_shuffle(dcpl) < 0)
            TEST_ERROR;
    }
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl_hi)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl_hi)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (H5Pget_nfilters(dcpl_out) != 2)
        TEST_ERROR;
    if (cfgstr_get_params(dcpl_out, 0, pbuf, sizeof(pbuf)) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level = 6") != 0)
        TEST_ERROR;
    if (H5Pget_filter2(dcpl_out, 1, NULL, NULL, NULL, 0, NULL, NULL) != H5Z_FILTER_SHUFFLE)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Pclose(fapl_hi) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = fapl_hi = H5I_INVALID_HID;
    PASSED();

    if (H5Pclose(fapl_dg) < 0)
        TEST_ERROR;
    if (H5Sclose(sid) < 0)
        TEST_ERROR;
    if (H5Zunregister(CFGSTR_FILTER_ID) < 0)
        TEST_ERROR;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_out);
        H5Pclose(fapl_dg);
        H5Pclose(fapl_hi);
        H5Dclose(dset);
        H5Sclose(sid);
        H5Fclose(file);
        H5Fclose(file2);
        H5Zunregister(CFGSTR_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Read test/testfiles/test_filters_v3.h5 (from test/gen_filters.c), to
 * catch a change to the format that encode and decode would both follow
 * ---------------------------------------------------------------------- */
static int
test_config_string_golden_file(void)
{
    hid_t       file = H5I_INVALID_HID, dset = H5I_INVALID_HID, dcpl = H5I_INVALID_HID;
    char        pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t      plen = 0;
    const char *data_file;

    TESTING("config string: decodes correctly from a checked-in golden file");

    data_file = H5_get_srcdir_filename("test_filters_v3.h5");
    if (NULL == data_file)
        TEST_ERROR;

    if ((file = H5Fopen(data_file, H5F_ACC_RDONLY, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dataset_with_filter", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;

    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "scale_type = \"int\", scale_factor = 3") != 0) {
        fprintf(
            stderr,
            "\n   golden file stored \"%s\"\n   expected  \"scale_type = \\\"int\\\", scale_factor = 3\"\n",
            pbuf);
        TEST_ERROR;
    }

    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0)
        TEST_ERROR;
    if (H5Fclose(file) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Dclose(dset);
        H5Fclose(file);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Hand-built version 3 extension block lists
 *
 * The block list is patched in place in a file written with version 1
 * object headers, which have no checksum.  It is located by searching for
 * EXT_CONFIG_STR and replaced with a list of the same size.
 * ---------------------------------------------------------------------- */

#define EXT_CONFIG_STR  "scale_type = \"int\", scale_factor = 3"
#define EXT_HDR_SIZE    8 /* type, flags, reserved, length */
#define EXT_LIST_SIZE   (2 + EXT_HDR_SIZE + sizeof(EXT_CONFIG_STR) - 1)
#define EXT_TYPE_CONFIG 0x0001
#define EXT_TYPE_BLOB   0x0002 /* reserved, critical, not defined by this library */
#define EXT_TYPE_UNUSED 0x7ABC /* an unassigned block type */
#define EXT_CRITICAL    0x01

/* H5Ewalk2 callback: set match->found when an entry has the requested
 * major and minor codes */
typedef struct {
    hid_t maj;
    hid_t min;
    bool  found;
} corrupt_err_match_t;

static herr_t
corrupt_find_err_cb(unsigned H5_ATTR_UNUSED n, const H5E_error2_t *err_desc, void *udata)
{
    corrupt_err_match_t *match = (corrupt_err_match_t *)udata;

    if (err_desc->maj_num == match->maj && err_desc->min_num == match->min)
        match->found = true;
    return 0;
}

/* Builder for a hand-made extension block list */
typedef struct {
    uint8_t bytes[EXT_LIST_SIZE];
    size_t  len;
} ext_list_t;

static void
ext_list_init(ext_list_t *list, unsigned count)
{
    list->bytes[0] = (uint8_t)(count & 0xff);
    list->bytes[1] = (uint8_t)((count >> 8) & 0xff);
    list->len      = 2;
}

/* Append a block header with the given type, flags and reserved byte,
 * declaring LENGTH payload bytes, followed by NDATA bytes of DATA (NDATA
 * may be less than LENGTH to declare a length that runs past the end of
 * the message).  Returns -1 if the list would outgrow EXT_LIST_SIZE. */
static int
ext_list_add_raw(ext_list_t *list, unsigned type, unsigned flags, unsigned reserved, uint32_t length,
                 const void *data, size_t ndata)
{
    uint8_t *p;

    if (list->len + EXT_HDR_SIZE + ndata > EXT_LIST_SIZE)
        return -1;
    p    = list->bytes + list->len;
    p[0] = (uint8_t)(type & 0xff);
    p[1] = (uint8_t)((type >> 8) & 0xff);
    p[2] = (uint8_t)flags;
    p[3] = (uint8_t)reserved;
    p[4] = (uint8_t)(length & 0xff);
    p[5] = (uint8_t)((length >> 8) & 0xff);
    p[6] = (uint8_t)((length >> 16) & 0xff);
    p[7] = (uint8_t)((length >> 24) & 0xff);
    if (ndata)
        memcpy(p + EXT_HDR_SIZE, data, ndata);
    list->len += EXT_HDR_SIZE + ndata;
    return 0;
}

/* Append a block with a zero reserved byte */
static int
ext_list_add(ext_list_t *list, unsigned type, unsigned flags, uint32_t length, const void *data, size_t ndata)
{
    return ext_list_add_raw(list, type, flags, 0, length, data, ndata);
}

/* Append a block whose payload is NPAD filler bytes */
static int
ext_list_add_pad(ext_list_t *list, unsigned type, unsigned flags, size_t npad)
{
    uint8_t pad[EXT_LIST_SIZE];

    if (npad > sizeof(pad))
        return -1;
    memset(pad, 0xA5, npad);
    return ext_list_add(list, type, flags, (uint32_t)npad, pad, npad);
}

/* Number of payload bytes left for a final block that fills the list */
static size_t
ext_list_room(const ext_list_t *list)
{
    return EXT_LIST_SIZE - list->len - EXT_HDR_SIZE;
}

/* Copy SRC to DST, replacing the extension block list of the filter that
 * carries EXT_CONFIG_STR with LIST, which must fill exactly EXT_LIST_SIZE
 * bytes.  Returns 0 on success, -1 on an I/O failure or if the list is not
 * found as expected. */
static int
patch_ext_list(const char *src, const char *dst, const ext_list_t *list)
{
    FILE       *in = NULL, *out = NULL;
    char       *buf       = NULL;
    const char *needle    = EXT_CONFIG_STR;
    size_t      nlen      = strlen(EXT_CONFIG_STR);
    long        fsize     = 0;
    long        offset    = -1;
    uint8_t    *hdr       = NULL;
    int         ret_value = -1;

    if (list->len != EXT_LIST_SIZE)
        goto done;

    if (NULL == (in = fopen(src, "rb")))
        goto done;
    if (fseek(in, 0, SEEK_END) != 0)
        goto done;
    if ((fsize = ftell(in)) < 0)
        goto done;
    rewind(in);

    if (NULL == (buf = (char *)malloc((size_t)fsize)))
        goto done;
    if (fread(buf, 1, (size_t)fsize, in) != (size_t)fsize)
        goto done;

    /* Locate the string; it must occur exactly once */
    for (long i = 2 + EXT_HDR_SIZE; i + (long)nlen <= fsize; i++)
        if (0 == memcmp(buf + i, needle, nlen)) {
            if (offset >= 0)
                goto done;
            offset = i - 2 - EXT_HDR_SIZE;
        }
    if (offset < 0)
        goto done;

    /* The list must be exactly one non-critical configuration string block
     * holding the string */
    hdr = (uint8_t *)buf + offset;
    if (hdr[0] != 1 || hdr[1] != 0)
        goto done;
    if (hdr[2] != (EXT_TYPE_CONFIG & 0xff) || hdr[3] != ((EXT_TYPE_CONFIG >> 8) & 0xff) || hdr[4] != 0 ||
        hdr[5] != 0)
        goto done;
    if (hdr[6] != (nlen & 0xff) || hdr[7] != ((nlen >> 8) & 0xff) || hdr[8] != 0 || hdr[9] != 0)
        goto done;

    memcpy(hdr, list->bytes, EXT_LIST_SIZE);

    if (NULL == (out = fopen(dst, "wb")))
        goto done;
    if (fwrite(buf, 1, (size_t)fsize, out) != (size_t)fsize)
        goto done;

    ret_value = 0;

done:
    if (in)
        fclose(in);
    if (out)
        fclose(out);
    free(buf);
    return ret_value;
}

/* Open DSET_NAME in FILENAME and return true if the open fails with an
 * error carrying MAJ/MIN on the stack */
static bool
corrupt_open_fails_with(const char *filename, const char *dset_name, hid_t maj, hid_t min)
{
    hid_t               file = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    corrupt_err_match_t match = {maj, min, false};

    H5E_BEGIN_TRY
    {
        file = H5Fopen(filename, H5F_ACC_RDONLY, H5P_DEFAULT);
        if (file >= 0) {
            dset = H5Dopen2(file, dset_name, H5P_DEFAULT);
            if (dset < 0)
                H5Ewalk2(H5E_DEFAULT, H5E_WALK_UPWARD, corrupt_find_err_cb, &match);
            else
                H5Dclose(dset);
            H5Fclose(file);
        }
    }
    H5E_END_TRY

    return dset < 0 && match.found;
}

/* Check DSET_NAME's data and, if EXPECT_CONFIG is not NULL, its parameter
 * string.  Returns 0 on success, -1 on failure. */
static int
ext_open_and_check(const char *filename, const char *dset_name, const char *expect_config)
{
    hid_t  file = H5I_INVALID_HID, dset = H5I_INVALID_HID, dcpl = H5I_INVALID_HID;
    int    rbuf[20];
    char   pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t plen = 0;

    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, H5P_DEFAULT)) < 0)
        goto error;
    if ((dset = H5Dopen2(file, dset_name, H5P_DEFAULT)) < 0)
        goto error;
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        goto error;
    for (int i = 0; i < 20; i++)
        if (rbuf[i] != i % 8)
            goto error;
    if (expect_config) {
        if ((dcpl = H5Dget_create_plist(dset)) < 0)
            goto error;
        if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
            goto error;
        if (strcmp(pbuf, expect_config) != 0) {
            fprintf(stderr, "\n   stored \"%s\"\n   expected \"%s\"\n", pbuf, expect_config);
            goto error;
        }
        if (H5Pclose(dcpl) < 0)
            goto error;
        dcpl = H5I_INVALID_HID;
    }
    if (H5Dclose(dset) < 0)
        goto error;
    if (H5Fclose(file) < 0)
        goto error;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Dclose(dset);
        H5Fclose(file);
    }
    H5E_END_TRY
    return -1;
}

/* Write GOOD_FILE: dataset "dset" carrying EXT_CONFIG_STR and dataset
 * "sibling" with the same filter and no string, both with version 1 object
 * headers and a version 3 pipeline message */
static int
ext_write_good_file(const char *good_file)
{
    hid_t        fapl = H5I_INVALID_HID, file = H5I_INVALID_HID, sid = H5I_INVALID_HID;
    hid_t        dcpl = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    hsize_t      dims[1] = {20}, chunk[1] = {10};
    int          buf[20];
    H5Z_params_t p;

    /* scale_factor = 3 keeps 3 bits of each integer */
    for (int i = 0; i < 20; i++)
        buf[i] = i % 8;

    /* Low bound EARLIEST gives a version 1 object header (no checksum); the
     * high bound admits the version 3 pipeline message */
    if ((fapl = H5Pcreate(H5P_FILE_ACCESS)) < 0)
        goto error;
    if (H5Pset_libver_bounds(fapl, H5F_LIBVER_EARLIEST, H5F_LIBVER_LATEST) < 0)
        goto error;
    if ((file = H5Fcreate(good_file, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        goto error;
    if ((sid = H5Screate_simple(1, dims, NULL)) < 0)
        goto error;

    for (int d = 0; d < 2; d++) {
        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
            goto error;
        if (H5Pset_chunk(dcpl, 1, chunk) < 0)
            goto error;
        if (d == 0) {
            p.type  = H5Z_PARAMS_STRING;
            p.u.str = EXT_CONFIG_STR;
            if (H5Pappend_filter(dcpl, H5Z_FILTER_SCALEOFFSET, 0, &p) < 0)
                goto error;
        }
        else if (H5Pset_scaleoffset(dcpl, H5Z_SO_INT, 3) < 0)
            goto error;
        if ((dset = H5Dcreate2(file, d == 0 ? "dset" : "sibling", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl,
                               H5P_DEFAULT)) < 0)
            goto error;
        if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, buf) < 0)
            goto error;
        if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0)
            goto error;
        dset = dcpl = H5I_INVALID_HID;
    }

    if (H5Sclose(sid) < 0 || H5Fclose(file) < 0 || H5Pclose(fapl) < 0)
        goto error;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Dclose(dset);
        H5Pclose(dcpl);
        H5Sclose(sid);
        H5Fclose(file);
        H5Pclose(fapl);
    }
    H5E_END_TRY
    return -1;
}

#define EXT_GOOD_FILE    "tfilter2_v3_ext_good.h5"
#define EXT_PATCHED_FILE "tfilter2_v3_ext_patched.h5"

static int
test_config_string_ext_unknown_blocks(void)
{
    const char *short_str = "scale_factor = 3";
    size_t      short_len = strlen(short_str);
    ext_list_t  list;

    TESTING("config string: unknown extension blocks are skipped or rejected by the critical bit");

    if (ext_write_good_file(EXT_GOOD_FILE) < 0)
        TEST_ERROR;

    /* The unpatched list reads back as written */
    if (ext_open_and_check(EXT_GOOD_FILE, "dset", EXT_CONFIG_STR) < 0)
        TEST_ERROR;

    /* A non-critical block of an unknown type after the configuration
     * string block is skipped */
    ext_list_init(&list, 2);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
        TEST_ERROR;
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (ext_open_and_check(EXT_PATCHED_FILE, "dset", short_str) < 0)
        TEST_ERROR;

    /* The same block before the configuration string block is skipped */
    ext_list_init(&list, 2);
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list) - EXT_HDR_SIZE - short_len) < 0)
        TEST_ERROR;
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (ext_open_and_check(EXT_PATCHED_FILE, "dset", short_str) < 0)
        TEST_ERROR;

    /* An entry holding only an unknown non-critical block has no stored
     * string, and introspection falls back to get_config */
    ext_list_init(&list, 1);
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (ext_open_and_check(EXT_PATCHED_FILE, "dset", NULL) < 0)
        TEST_ERROR;

    /* The reserved byte, and flag bits other than the critical bit of an
     * unknown block type, are ignored */
    ext_list_init(&list, 2);
    if (ext_list_add_raw(&list, EXT_TYPE_CONFIG, 0, 0xFF, (uint32_t)short_len, short_str, short_len) < 0)
        TEST_ERROR;
    if (ext_list_add_raw(&list, EXT_TYPE_UNUSED, 0xFE, 0xFF, (uint32_t)ext_list_room(&list), EXT_CONFIG_STR,
                         ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (ext_open_and_check(EXT_PATCHED_FILE, "dset", short_str) < 0)
        TEST_ERROR;

    /* A critical block of an unknown type makes the dataset open fail,
     * whether it comes before or after the configuration string block,
     * while the sibling dataset in the same file still opens */
    for (int before = 0; before < 2; before++) {
        ext_list_init(&list, 2);
        if (before) {
            if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, EXT_CRITICAL,
                                 ext_list_room(&list) - EXT_HDR_SIZE - short_len) < 0)
                TEST_ERROR;
            if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
                TEST_ERROR;
        }
        else {
            if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
                TEST_ERROR;
            if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, EXT_CRITICAL, ext_list_room(&list)) < 0)
                TEST_ERROR;
        }
        if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
            TEST_ERROR;
        if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
            TEST_ERROR;
        if (ext_open_and_check(EXT_PATCHED_FILE, "sibling", NULL) < 0)
            TEST_ERROR;
    }

    /* Block type 0x0002 is reserved for a critical block this library does
     * not define, so it is rejected like any other unknown critical block */
    ext_list_init(&list, 2);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
        TEST_ERROR;
    if (ext_list_add_pad(&list, EXT_TYPE_BLOB, EXT_CRITICAL, ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
        TEST_ERROR;

    remove(EXT_GOOD_FILE);
    remove(EXT_PATCHED_FILE);
    PASSED();
    return 0;

error:
    remove(EXT_GOOD_FILE);
    remove(EXT_PATCHED_FILE);
    return -1;
}

static int
test_config_string_corrupted_decode(void)
{
    const char *short_str = "scale_factor = 3";
    size_t      short_len = strlen(short_str);
    ext_list_t  list;
    size_t      half;

    TESTING("config string: malformed on-disk extension block lists are rejected");

    if (ext_write_good_file(EXT_GOOD_FILE) < 0)
        TEST_ERROR;

    /* A configuration string length above H5Z_CONFIG_STRING_MAX */
    ext_list_init(&list, 1);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, H5Z_CONFIG_STRING_MAX + 1, NULL, 0) < 0)
        TEST_ERROR;
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list)) < 0) /* filler, never read */
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
        TEST_ERROR;

    /* A configuration string length under H5Z_CONFIG_STRING_MAX that runs
     * past the end of the message */
    ext_list_init(&list, 1);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, 2000, EXT_CONFIG_STR, strlen(EXT_CONFIG_STR)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_OHDR, H5E_OVERFLOW))
        TEST_ERROR;

    /* A non-critical unknown block whose length runs past the end of the
     * message, including one that would wrap a 32-bit offset */
    for (int wrap = 0; wrap < 2; wrap++) {
        ext_list_init(&list, 1);
        if (ext_list_add(&list, EXT_TYPE_UNUSED, 0, wrap ? UINT32_MAX : 2000, EXT_CONFIG_STR,
                         strlen(EXT_CONFIG_STR)) < 0)
            TEST_ERROR;
        if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
            TEST_ERROR;
        if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_OHDR, H5E_OVERFLOW))
            TEST_ERROR;
    }

    /* A block count larger than the number of blocks the message holds */
    ext_list_init(&list, 3);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)short_len, short_str, short_len) < 0)
        TEST_ERROR;
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_OHDR, H5E_OVERFLOW))
        TEST_ERROR;

    /* Two configuration string blocks in one entry */
    half = (EXT_LIST_SIZE - 2 - 2 * EXT_HDR_SIZE) / 2;
    ext_list_init(&list, 2);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)half, EXT_CONFIG_STR, half) < 0)
        TEST_ERROR;
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)ext_list_room(&list), EXT_CONFIG_STR,
                     ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
        TEST_ERROR;

    /* A configuration string block setting a flags bit that type does not
     * define */
    ext_list_init(&list, 1);
    if (ext_list_add(&list, EXT_TYPE_CONFIG, 0x02, (uint32_t)strlen(EXT_CONFIG_STR), EXT_CONFIG_STR,
                     strlen(EXT_CONFIG_STR)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
        TEST_ERROR;

    /* Two blocks of the same unknown, non-critical type in one entry */
    ext_list_init(&list, 2);
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, half) < 0)
        TEST_ERROR;
    if (ext_list_add_pad(&list, EXT_TYPE_UNUSED, 0, ext_list_room(&list)) < 0)
        TEST_ERROR;
    if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
        TEST_ERROR;
    if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
        TEST_ERROR;

    /* A configuration string holding a NUL byte */
    {
        char nul_str[sizeof(EXT_CONFIG_STR)];

        memcpy(nul_str, EXT_CONFIG_STR, sizeof(nul_str));
        nul_str[5] = '\0';
        ext_list_init(&list, 1);
        if (ext_list_add(&list, EXT_TYPE_CONFIG, 0, (uint32_t)strlen(EXT_CONFIG_STR), nul_str,
                         strlen(EXT_CONFIG_STR)) < 0)
            TEST_ERROR;
        if (patch_ext_list(EXT_GOOD_FILE, EXT_PATCHED_FILE, &list) < 0)
            TEST_ERROR;
        if (!corrupt_open_fails_with(EXT_PATCHED_FILE, "dset", H5E_PLINE, H5E_CANTLOAD))
            TEST_ERROR;
    }

    /* The sibling dataset is unaffected by any of the above */
    if (ext_open_and_check(EXT_PATCHED_FILE, "sibling", NULL) < 0)
        TEST_ERROR;

    remove(EXT_GOOD_FILE);
    remove(EXT_PATCHED_FILE);
    PASSED();
    return 0;

error:
    remove(EXT_GOOD_FILE);
    remove(EXT_PATCHED_FILE);
    return -1;
}

/* -----------------------------------------------------------------------
 * An H5Z_class2_t filter and an H5Z_class4_t filter in the same pipeline
 * ---------------------------------------------------------------------- */
#define MIXV2_FILTER_ID 533
#define MIXV4_FILTER_ID 534

/* XOR is its own inverse, so count calls to confirm the filters ran */
static int mixv2_calls = 0;
static int mixv4_calls = 0;

/* Both filters are byte-reversible transforms so a data round-trip actually
 * proves each ran, rather than passing vacuously as a no-op would. */
static size_t
mixv2_filter_func(unsigned int flags, size_t H5_ATTR_UNUSED cd_nelmts,
                  const unsigned int H5_ATTR_UNUSED cd_values[], size_t nbytes,
                  size_t H5_ATTR_UNUSED *buf_size, void **buf)
{
    unsigned char *p = (unsigned char *)*buf;
    size_t         i;

    (void)flags; /* XOR is its own inverse, so encode and decode are identical */
    mixv2_calls++;
    for (i = 0; i < nbytes; i++)
        p[i] ^= 0x5AU;
    return nbytes;
}

static size_t
mixv4_filter_func(unsigned int flags, size_t H5_ATTR_UNUSED cd_nelmts,
                  const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx,
                  hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                  const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                  void **buf)
{
    unsigned char *p = (unsigned char *)*buf;
    size_t         i;

    (void)flags;
    mixv4_calls++;
    for (i = 0; i < nbytes; i++)
        p[i] ^= 0xA5U;
    return nbytes;
}

static herr_t
mixv4_set_config(const H5Z_config_t *config, unsigned H5_ATTR_UNUSED *flags, size_t *cd_nelmts,
                 unsigned cd_values[], size_t cd_values_size)
{
    int64_t lvl = 0;

    if (H5Zconfig_get_int(config, "level", &lvl) < 0)
        return FAIL;

    /* Pass 1: size query.  Pass 2: populate.  Both must report the same
     * count, and the second pass must respect the caller's capacity. */
    *cd_nelmts = 1;
    if (cd_values == NULL)
        return SUCCEED;
    if (cd_values_size < 1)
        return FAIL;
    cd_values[0] = (unsigned)lvl;
    return SUCCEED;
}

static const H5Z_class2_t mixv2_cls = {
    H5Z_CLASS_T_VERS,                       /* version         */
    MIXV2_FILTER_ID,                        /* id              */
    1,                                      /* encoder_present */
    1,                                      /* decoder_present */
    "legacy v2 filter (free-form comment)", /* name: v2 permits arbitrary text */
    NULL,                                   /* can_apply       */
    NULL,                                   /* set_local       */
    mixv2_filter_func,                      /* filter          */
};

static const H5Z_class4_t mixv4_cls = {
    H5Z_CLASS_T_VERS_4, /* version         */
    MIXV4_FILTER_ID,    /* id              */
    1,                  /* encoder_present */
    1,                  /* decoder_present */
    "mixv4",            /* canonical name  */
    NULL,               /* can_apply       */
    NULL,               /* set_local       */
    mixv4_filter_func,  /* filter          */
    0,                  /* feature_flags */
    mixv4_set_config,   /* set_config      */
    NULL,               /* get_config      */
    NULL,               /* description     */
};

static int
test_mixed_v2_v4_pipeline(hid_t fapl)
{
    hid_t    file = H5I_INVALID_HID, dcpl = H5I_INVALID_HID, sid = H5I_INVALID_HID;
    hid_t    dset = H5I_INVALID_HID, dcpl_out = H5I_INVALID_HID;
    hsize_t  dims[2] = {8, 8}, chunk[2] = {4, 4};
    char     filename[1024];
    int      wbuf[8][8], rbuf[8][8];
    int      i, j;
    char     pbuf[256];
    size_t   plen = 0;
    unsigned nfilt;

    if (H5Zregister(&mixv2_cls) < 0)
        TEST_ERROR;
    if (H5Zregister(&mixv4_cls) < 0)
        TEST_ERROR;

    TESTING("mixed pipeline: class2 and class4 filters in one dataset");

    for (i = 0; i < 8; i++)
        for (j = 0; j < 8; j++)
            wbuf[i][j] = i * 8 + j;

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk(dcpl, 2, chunk) < 0)
        TEST_ERROR;

    /* Order matters and must survive: the class2 filter (raw cd_values), then
     * a built-in, then the class4 filter (configuration string). */
    if (H5Pset_filter(dcpl, MIXV2_FILTER_ID, H5Z_FLAG_MANDATORY, 0, NULL) < 0)
        TEST_ERROR;
    if (H5Pset_shuffle(dcpl) < 0)
        TEST_ERROR;
    {
        H5Z_params_t p;
        p.type  = H5Z_PARAMS_STRING;
        p.u.str = "level = 7";
        if (H5Pappend_filter(dcpl, MIXV4_FILTER_ID, H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
    }

    h5_fixname(FILENAME[2], fapl, filename, sizeof(filename));
    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "mixed", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, wbuf) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dset = file = dcpl = H5I_INVALID_HID;

    /* Both must have run on the write path. */
    if (mixv2_calls == 0 || mixv4_calls == 0)
        TEST_ERROR;
    mixv2_calls = mixv4_calls = 0;

    /* Reopen: both filters must run in reverse and reproduce the data. */
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "mixed", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    memset(rbuf, 0, sizeof(rbuf));
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        TEST_ERROR;
    if (memcmp(wbuf, rbuf, sizeof(wbuf)) != 0)
        TEST_ERROR;
    /* ... and on the read path, which is what makes the compare meaningful. */
    if (mixv2_calls == 0 || mixv4_calls == 0)
        TEST_ERROR;

    /* Pipeline shape and per-entry introspection. */
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if ((nfilt = (unsigned)H5Pget_nfilters(dcpl_out)) != 3)
        TEST_ERROR;

    /* Entry 0: the class2 filter, in its original position, with no stored
     * string -- it was configured through the raw cd_values path. */
    if (H5Pget_filter2(dcpl_out, 0, NULL, NULL, NULL, 0, NULL, NULL) != MIXV2_FILTER_ID)
        TEST_ERROR;
    plen = 0;
    H5E_BEGIN_TRY
    {
        (void)H5Pget_filter_params_by_idx(dcpl_out, 0, NULL, 0, &plen);
    }
    H5E_END_TRY
    if (plen != 0)
        TEST_ERROR;

    /* Entry 1: the built-in, undisturbed between the two plugins. */
    if (H5Pget_filter2(dcpl_out, 1, NULL, NULL, NULL, 0, NULL, NULL) != H5Z_FILTER_SHUFFLE)
        TEST_ERROR;

    /* Entry 2: the class4 filter, still carrying its configuration string. */
    if (H5Pget_filter2(dcpl_out, 2, NULL, NULL, NULL, 0, NULL, NULL) != MIXV4_FILTER_ID)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl_out, 2, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "level = 7") != 0) {
        fprintf(stderr, "\n   entry 2 stored \"%s\", expected \"level = 7\"\n", pbuf);
        TEST_ERROR;
    }

    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Sclose(sid) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = sid = H5I_INVALID_HID;

    if (H5Zunregister(MIXV2_FILTER_ID) < 0 || H5Zunregister(MIXV4_FILTER_ID) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_out);
        H5Dclose(dset);
        H5Fclose(file);
        H5Sclose(sid);
        H5Zunregister(MIXV2_FILTER_ID);
        H5Zunregister(MIXV4_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pdecode() rejects an oversized config_len and an unknown encoding
 * version
 * ---------------------------------------------------------------------- */
static int
test_config_string_pdecode_corrupted(void)
{
    hid_t    dcpl = H5I_INVALID_HID, dcpl_dec = H5I_INVALID_HID;
    void    *enc_buf  = NULL;
    size_t   enc_size = 0;
    char    *padded   = NULL;
    size_t   padded_len;
    uint8_t *needle = NULL;
    size_t   i;

    TESTING("config string: corrupted H5Pdecode() config_len is rejected, not overflowed");

    if (H5Zregister(&cfgstr_cls) < 0)
        TEST_ERROR;

    /* At least 256 bytes, so the encoded length takes 2 bytes and can be
     * patched above H5Z_CONFIG_STRING_MAX in place */
    padded_len = 320;
    if (NULL == (padded = (char *)malloc(padded_len + 1)))
        TEST_ERROR;
    {
        int      n   = snprintf(padded, padded_len + 1, "level=9");
        size_t   pos = (size_t)n;
        unsigned k;
        for (k = 0; pos + 16 < padded_len; k++) {
            int flen = snprintf(padded + pos, padded_len + 1 - pos, ",p%u=1", k);
            if (flen < 0)
                break;
            pos += (size_t)flen;
        }
        padded[pos] = '\0';
        padded_len  = pos;
    }
    if (padded_len < 256) {
        free(padded);
        TEST_ERROR; /* sanity: must be long enough to force a 2-byte length prefix */
    }

    if ((dcpl = cfgstr_make_dcpl(padded)) < 0) {
        free(padded);
        TEST_ERROR;
    }

    if (H5Pencode2(dcpl, NULL, &enc_size, H5P_DEFAULT) < 0)
        TEST_ERROR;
    if (NULL == (enc_buf = malloc(enc_size)))
        TEST_ERROR;
    if (H5Pencode2(dcpl, enc_buf, &enc_size, H5P_DEFAULT) < 0)
        TEST_ERROR;

    /* Locate the stored string inside the encoded buffer and read the
     * 2-byte little-endian length field immediately preceding it. */
    for (i = 0; i + padded_len <= enc_size; i++) {
        if (memcmp((uint8_t *)enc_buf + i, padded, padded_len) == 0) {
            needle = (uint8_t *)enc_buf + i;
            break;
        }
    }
    if (NULL == needle || i < 2) {
        free(padded);
        TEST_ERROR; /* the encoding changed shape; nothing to patch */
    }
    {
        uint16_t stored_len = (uint16_t)(needle[-2] | (needle[-1] << 8));
        if (stored_len != padded_len) {
            free(padded);
            TEST_ERROR; /* not the expected field; refuse to patch blindly */
        }
    }
    free(padded);

    {
        uint16_t bad_len = 60000;
        needle[-2]       = (uint8_t)(bad_len & 0xff);
        needle[-1]       = (uint8_t)((bad_len >> 8) & 0xff);
    }

    H5E_BEGIN_TRY
    {
        dcpl_dec = H5Pdecode(enc_buf);
    }
    H5E_END_TRY
    if (dcpl_dec >= 0) {
        H5Pclose(dcpl_dec);
        TEST_ERROR; /* must fail: config_len exceeds H5Z_CONFIG_STRING_MAX */
    }

    /* Restore the length; the buffer must decode again */
    needle[-2] = (uint8_t)(padded_len & 0xff);
    needle[-1] = (uint8_t)((padded_len >> 8) & 0xff);
    if ((dcpl_dec = H5Pdecode(enc_buf)) < 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_dec) < 0)
        TEST_ERROR;
    dcpl_dec = H5I_INVALID_HID;

    /* The extended form starts with a zero byte, then the version */
    needle = NULL;
    for (i = 0; i + 8 <= enc_size; i++) {
        if (memcmp((uint8_t *)enc_buf + i, "pline", 6) == 0) {
            needle = (uint8_t *)enc_buf + i + 6;
            break;
        }
    }
    if (NULL == needle || needle[0] != 0 || needle[1] != 1)
        TEST_ERROR;
    needle[1] = 2;
    H5E_BEGIN_TRY
    {
        dcpl_dec = H5Pdecode(enc_buf);
    }
    H5E_END_TRY
    if (dcpl_dec >= 0) {
        H5Pclose(dcpl_dec);
        TEST_ERROR; /* must fail: unknown pipeline encoding version */
    }
    dcpl_dec = H5I_INVALID_HID;

    free(enc_buf);
    enc_buf = NULL;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    if (H5Zunregister(CFGSTR_FILTER_ID) < 0)
        TEST_ERROR;
    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl_dec);
        H5Pclose(dcpl);
        H5Zunregister(CFGSTR_FILTER_ID);
    }
    H5E_END_TRY
    free(enc_buf);
    return -1;
}

/* -----------------------------------------------------------------------
 * Canonicalization of the stored configuration string
 *
 * This filter stores its double bit-for-bit in cd_values.
 * ---------------------------------------------------------------------- */

#define CANON_FILTER_ID 532

static herr_t
canon_set_config(const H5Z_config_t *config, unsigned H5_ATTR_UNUSED *flags, size_t *cd_nelmts,
                 unsigned cd_values[], size_t cd_values_size)
{
    double rate = 0.0;

    /* A double occupies two unsigned slots; cd_values_size is an element
     * count, matching the value H5Pappend_filter passes. */
    *cd_nelmts = 2;
    if (cd_values) {
        if (cd_values_size < 2)
            return FAIL;
        if (H5Zconfig_get_double(config, "rate", &rate) < 0)
            return FAIL;
        memcpy(cd_values, &rate, sizeof(rate));
    }
    return SUCCEED;
}

static herr_t
canon_get_config(unsigned H5_ATTR_UNUSED flags, size_t cd_nelmts, const unsigned cd_values[], char *buf,
                 size_t *buf_size)
{
    double rate = 0.0;
    size_t needed;

    if (cd_nelmts >= 2)
        memcpy(&rate, cd_values, sizeof(rate));
    needed = (size_t)snprintf(NULL, 0, "rate = %.16e", rate) + 1;
    if (buf_size)
        *buf_size = needed;
    if (buf)
        snprintf(buf, needed, "rate = %.16e", rate);
    return SUCCEED;
}

static size_t
canon_filter_func(unsigned int H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
                  const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx,
                  hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                  const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                  void H5_ATTR_UNUSED **buf)
{
    return nbytes; /* pass-through */
}

static const H5Z_class4_t canon_cls = {
    H5Z_CLASS_T_VERS_4, /* version         */
    CANON_FILTER_ID,    /* id              */
    1,                  /* encoder_present */
    1,                  /* decoder_present */
    "canon_filter",     /* name            */
    NULL,               /* can_apply       */
    NULL,               /* set_local       */
    canon_filter_func,  /* filter          */
    0,                  /* feature_flags */
    canon_set_config,   /* set_config      */
    canon_get_config,   /* get_config      */
    NULL,               /* description     */
};

/* Append CANON_FILTER_ID configured with PARAMS and return the DCPL */
static hid_t
canon_make_dcpl(const char *params)
{
    hid_t        dcpl     = H5I_INVALID_HID;
    hsize_t      chunk[2] = {4, 4};
    H5Z_params_t p;

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        return H5I_INVALID_HID;
    if (H5Pset_chunk(dcpl, 2, chunk) < 0)
        goto error;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = params;
    if (H5Pappend_filter(dcpl, CANON_FILTER_ID, 0, &p) < 0)
        goto error;
    return dcpl;
error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
    }
    H5E_END_TRY
    return H5I_INVALID_HID;
}

/* Assert that appending INPUT stores exactly EXPECT */
static int
canon_check(const char *input, const char *expect)
{
    hid_t  dcpl = H5I_INVALID_HID;
    char   pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t plen = 0;

    if ((dcpl = canon_make_dcpl(input)) < 0)
        return -1;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        goto error;
    if (strcmp(pbuf, expect) != 0) {
        fprintf(stderr, "\n   input  \"%s\"\n   stored \"%s\"\n   expect \"%s\"\n", input, pbuf, expect);
        goto error;
    }
    if (H5Pclose(dcpl) < 0)
        return -1;
    return 0;
error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
    }
    H5E_END_TRY
    return -1;
}

/* Recover the double that set_config packed into cd_values */
static int
canon_stored_double(hid_t dcpl, double *out)
{
    unsigned     cd[8];
    size_t       cd_nelmts = 8;
    unsigned     flags     = 0;
    char         name[64];
    unsigned     cfg = 0;
    H5Z_filter_t id;

    id = H5Pget_filter2(dcpl, 0, &flags, &cd_nelmts, cd, sizeof(name), name, &cfg);
    if (id < 0 || cd_nelmts < 2)
        return -1;
    memcpy(out, cd, sizeof(*out));
    return 0;
}

static int
test_config_canonicalization(hid_t fapl)
{
    hid_t   dcpl = H5I_INVALID_HID, sid = H5I_INVALID_HID, file = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    hid_t   dcpl_out = H5I_INVALID_HID;
    hsize_t dims[2]  = {8, 8};
    char    filename[1024];
    char    pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t  plen = 0;
    double  got  = 0.0;

    if (H5Zregister(&canon_cls) < 0)
        TEST_ERROR;

    /* --- canon-01: a plain bare string is stored unchanged --- */
    TESTING("canonicalization: bare string stored unchanged");
    if (canon_check("rate = 1.5", "rate = 1.5") < 0)
        TEST_ERROR;
    PASSED();

    /* --- canon-02: outer braces are stripped --- */
    TESTING("canonicalization: outer braces stripped");
    if (canon_check("{rate = 1.5}", "rate = 1.5") < 0)
        TEST_ERROR;
    if (canon_check("{ rate = 1.5 }", "rate = 1.5") < 0)
        TEST_ERROR;
    if (canon_check("  {rate = 1.5}  ", "rate = 1.5") < 0)
        TEST_ERROR;
    PASSED();

    /* --- canon-03: a hex-float is not TOML and is rejected --- */
    TESTING("canonicalization: hex-float literal is rejected");
    H5E_BEGIN_TRY
    {
        dcpl = canon_make_dcpl("rate = 0x1.8p+1");
    }
    H5E_END_TRY
    if (dcpl != H5I_INVALID_HID)
        TEST_ERROR;
    PASSED();

    /* --- canon-05: string values are stored unchanged --- */
    TESTING("canonicalization: hex-float text inside a string is preserved");
    if (canon_check("rate = 1.5, note = \"0x1.8p+1\"", "rate = 1.5, note = \"0x1.8p+1\"") < 0)
        TEST_ERROR;
    if (canon_check("rate = 1.5, note = '0x1.8p+1'", "rate = 1.5, note = '0x1.8p+1'") < 0)
        TEST_ERROR;
    PASSED();

    /* --- canon-07: the canonical form is itself valid set_config input --- */
    TESTING("canonicalization: stored form round-trips through set_config");
    if ((dcpl = canon_make_dcpl("{rate = 3.5}")) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    /* Feed the stored string back in; it must parse and yield the same value */
    if ((dcpl = canon_make_dcpl(pbuf)) < 0)
        TEST_ERROR;
    if (canon_stored_double(dcpl, &got) < 0)
        TEST_ERROR;
    if (memcmp(&got, &(double){3.5}, sizeof(got)) != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- canon-08: the canonical form survives to the file and back with no
     *               plugin loaded (the case a non-HDF5 reader faces) --- */
    TESTING("canonicalization: canonical form persists and reads back plugin-free");
    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    h5_fixname(FILENAME[1], fapl, filename, sizeof(filename));
    if ((dcpl = canon_make_dcpl("{ rate = 3.0 }")) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;

    if (H5Zunregister(CANON_FILTER_ID) < 0) /* only the stored bytes remain */
        TEST_ERROR;
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl_out, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 3.0") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Sclose(sid) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = sid = H5I_INVALID_HID;
    if (H5Zregister(&canon_cls) < 0)
        TEST_ERROR;
    PASSED();

    /* --- canon-09: re-applying a stored string reproduces it exactly --- */
    TESTING("canonicalization: stored form is a fixed point");
    {
        /* Check plen too, so a truncated read cannot pass */
        char s1[128];
        char s2[128];
        char s3[128];

        /* 2^-36, from issue #6153 (a zfp tolerance) */
        if ((dcpl = canon_make_dcpl("{ rate = 1.4551915228366852e-11 }")) < 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, s1, sizeof(s1), &plen) < 0)
            TEST_ERROR;
        if (plen >= sizeof(s1))
            TEST_ERROR;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
        if (strcmp(s1, "rate = 1.4551915228366852e-11") != 0) {
            fprintf(stderr, "\n   stored \"%s\"\n", s1);
            TEST_ERROR;
        }

        /* Cycle 1: feed the stored bytes back in */
        if ((dcpl = canon_make_dcpl(s1)) < 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, s2, sizeof(s2), &plen) < 0)
            TEST_ERROR;
        if (plen >= sizeof(s2))
            TEST_ERROR;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
        if (strcmp(s1, s2) != 0)
            TEST_ERROR;

        /* Cycle 2: still byte-identical, and the value survived both hops */
        if ((dcpl = canon_make_dcpl(s2)) < 0)
            TEST_ERROR;
        if (H5Pget_filter_params_by_idx(dcpl, 0, s3, sizeof(s3), &plen) < 0)
            TEST_ERROR;
        if (plen >= sizeof(s3))
            TEST_ERROR;
        if (canon_stored_double(dcpl, &got) < 0)
            TEST_ERROR;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
        if (strcmp(s2, s3) != 0)
            TEST_ERROR;
        if (memcmp(&got, &(double){0x1p-36}, sizeof(got)) != 0)
            TEST_ERROR;
    }
    PASSED();

    /* --- canon-10: a power of two written with 17 significant digits
     * parses to exactly that double.  Subnormal exponents are skipped if
     * this platform's libc flushes them to zero. --- */
    TESTING("canonicalization: %.16e decimal is exact at powers of two");
    {
        static const int exps[] = {-1074, -1073, -1022, -1021, -100, -37, -36, -35,
                                   -1,    0,     1,     52,    53,   100, 512, 1023};
        size_t           i;
        bool             subnormals_ok = subnormals_round_trip();

        if (!subnormals_ok)
            puts("    (skipping true-subnormal exponents: this platform's strtod()/printf() "
                 "flush them to zero)");

        for (i = 0; i < sizeof(exps) / sizeof(exps[0]); i++) {
            char   decstr[64];
            double want = pow2_exact(exps[i]);
            double got2 = 0.0;

            if (!subnormals_ok && exps[i] < -1022)
                continue;

            snprintf(decstr, sizeof(decstr), "rate = %.16e", want);

            if ((dcpl = canon_make_dcpl(decstr)) < 0)
                TEST_ERROR;
            if (canon_stored_double(dcpl, &got2) < 0)
                TEST_ERROR;
            if (H5Pclose(dcpl) < 0)
                TEST_ERROR;
            dcpl = H5I_INVALID_HID;

            if (memcmp(&got2, &want, sizeof(want)) != 0) {
                fprintf(stderr, "\n   2^%d: \"%s\" -> %a, want %a\n", exps[i], decstr, got2, want);
                TEST_ERROR;
            }
        }
    }
    PASSED();

    if (H5Zunregister(CANON_FILTER_ID) < 0)
        TEST_ERROR;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_out);
        H5Dclose(dset);
        H5Fclose(file);
        H5Sclose(sid);
        H5Zunregister(CANON_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * set_local must not discard the stored configuration string
 *
 * The input is unspaced so it can be told apart from get_config's output.
 * ---------------------------------------------------------------------- */
static int
test_set_local_keeps_config(hid_t fapl)
{
    hid_t        dcpl = H5I_INVALID_HID, sid = H5I_INVALID_HID, file = H5I_INVALID_HID;
    hid_t        dset = H5I_INVALID_HID, dcpl_out = H5I_INVALID_HID;
    hsize_t      dims[2] = {8, 8}, chunk[2] = {4, 4};
    char         filename[1024];
    char         pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t       plen    = 0;
    const char  *compact = "scale_type=\"int\",scale_factor=8";
    H5Z_params_t p;

    TESTING("set_local preserves the stored configuration string");

    h5_fixname(FILENAME[1], fapl, filename, sizeof(filename));

    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk(dcpl, 2, chunk) < 0)
        TEST_ERROR;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = compact;
    if (H5Pappend_filter(dcpl, H5Z_FILTER_SCALEOFFSET, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;

    /* Present in the DCPL before H5Dcreate runs set_local */
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, compact) != 0)
        TEST_ERROR;

    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    /* H5Dcreate invokes scaleoffset's set_local -> H5P_modify_filter */
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;

    /* Still the compact form in the new dataset's DCPL, after set_local */
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl_out, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, compact) != 0) {
        fprintf(stderr, "\n   expected stored \"%s\"\n   got             \"%s\"\n", compact, pbuf);
        TEST_ERROR;
    }
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dcpl_out = dset = dcpl = file = H5I_INVALID_HID;

    /* Still the compact form after reopening: the stored string was
     * written to the file */
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl_out, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, compact) != 0) {
        fprintf(stderr, "\n   expected stored \"%s\"\n   got             \"%s\"\n", compact, pbuf);
        TEST_ERROR;
    }
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Sclose(sid) < 0)
        TEST_ERROR;

    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_out);
        H5Dclose(dset);
        H5Fclose(file);
        H5Sclose(sid);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * Filter context: H5Z_FEAT_FILTER_CONFIG and H5Zctx_get_config()
 *
 * CTXCFG_FILTER_ID sets H5Z_FEAT_FILTER_CONFIG and has no set_config.  Its
 * callback reads "level" and "rate" through the context and XORs every
 * byte with a key derived from them, so data round-trips only if encode and
 * decode see the same configuration.  It records what it saw.
 * ---------------------------------------------------------------------- */
#define CTXCFG_FILTER_ID   540
#define CTXNOCFG_FILTER_ID 541
#define CTXCFG_FILE        "tfilter2_ctx.h5"
#define CTXCFG_COPY_FILE   "tfilter2_ctx_copy.h5"
#define CTXCFG_STR         "level = 7, rate = 2.5"

typedef struct {
    size_t  calls;
    bool    had_config; /* H5Zctx_get_config() returned non-NULL on the last call */
    int64_t level;      /* values used on the last call */
    double  rate;
} ctxcfg_seen_t;

static ctxcfg_seen_t g_ctxcfg;
static ctxcfg_seen_t g_ctxnocfg;

static size_t
ctxcfg_filter_cb(unsigned int H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
                 const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t *ctx,
                 hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                 const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                 void **buf)
{
    const H5Z_config_t *cfg   = H5Zctx_get_config(ctx);
    int64_t             level = 1; /* defaults when there is no string */
    double              rate  = 1.0;
    unsigned char      *p     = (unsigned char *)*buf;
    unsigned char       key;

    if (cfg) {
        if (H5Zconfig_get_int(cfg, "level", &level) < 0 || H5Zconfig_get_double(cfg, "rate", &rate) < 0)
            return 0;
    }
    g_ctxcfg.calls++;
    g_ctxcfg.had_config = (cfg != NULL);
    g_ctxcfg.level      = level;
    g_ctxcfg.rate       = rate;

    key = (unsigned char)(level * 31 + (int64_t)(rate * 4.0));
    for (size_t u = 0; u < nbytes; u++)
        p[u] ^= key;
    return nbytes;
}

static size_t
ctxnocfg_filter_cb(unsigned int H5_ATTR_UNUSED flags, size_t H5_ATTR_UNUSED cd_nelmts,
                   const unsigned int H5_ATTR_UNUSED *cd_values, const H5Z_filter_ctx_t *ctx,
                   hid_t H5_ATTR_UNUSED dxpl_id, size_t H5_ATTR_UNUSED ndims,
                   const hsize_t H5_ATTR_UNUSED *scaled, size_t nbytes, size_t H5_ATTR_UNUSED *buf_size,
                   void H5_ATTR_UNUSED **buf)
{
    g_ctxnocfg.calls++;
    g_ctxnocfg.had_config = (H5Zctx_get_config(ctx) != NULL);
    return nbytes;
}

/* Accepts any keys and produces no cd_values */
static herr_t
ctxnocfg_set_config(const H5Z_config_t H5_ATTR_UNUSED *config, unsigned H5_ATTR_UNUSED *flags,
                    size_t *cd_nelmts, unsigned H5_ATTR_UNUSED cd_values[],
                    size_t H5_ATTR_UNUSED cd_values_size)
{
    *cd_nelmts = 0;
    return 0;
}

static const H5Z_class4_t ctxcfg_cls = {
    H5Z_CLASS_T_VERS_4,
    CTXCFG_FILTER_ID,
    1,
    1,
    "ctx_config_filter",
    NULL,
    NULL,
    ctxcfg_filter_cb,
    H5Z_FEAT_FILTER_CONFIG, /* feature_flags */
    NULL,                   /* set_config: the library only checks syntax */
    NULL,                   /* get_config */
    NULL,
};

static const H5Z_class4_t ctxnocfg_cls = {
    H5Z_CLASS_T_VERS_4,
    CTXNOCFG_FILTER_ID,
    1,
    1,
    "ctx_noconfig_filter",
    NULL,
    NULL,
    ctxnocfg_filter_cb,
    0,
    ctxnocfg_set_config,
    NULL,
    NULL,
};

/* Write and read back DSET_NAME through DCPL; returns 0 if the data
 * round-trips */
static int
ctxcfg_write_read(hid_t file, const char *dset_name, hid_t dcpl)
{
    hid_t   sid = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    hsize_t dims[1] = {64};
    int     wbuf[64], rbuf[64];

    for (int i = 0; i < 64; i++)
        wbuf[i] = i * 1000 + 7;
    if ((sid = H5Screate_simple(1, dims, NULL)) < 0)
        goto error;
    if ((dset = H5Dcreate2(file, dset_name, H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        goto error;
    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, wbuf) < 0)
        goto error;
    if (H5Dclose(dset) < 0)
        goto error;
    dset = H5I_INVALID_HID;
    if (H5Fflush(file, H5F_SCOPE_GLOBAL) < 0)
        goto error;
    if ((dset = H5Dopen2(file, dset_name, H5P_DEFAULT)) < 0)
        goto error;
    memset(rbuf, 0, sizeof(rbuf));
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        goto error;
    if (memcmp(wbuf, rbuf, sizeof(wbuf)) != 0)
        goto error;
    H5Dclose(dset);
    H5Sclose(sid);
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Dclose(dset);
        H5Sclose(sid);
    }
    H5E_END_TRY
    return -1;
}

/* Read DSET_NAME from FILENAME (a fresh open) and check the data and what
 * the filter saw on decode */
static int
ctxcfg_reread(const char *filename, const char *dset_name, bool expect_config, int64_t level, double rate)
{
    hid_t file = H5I_INVALID_HID, dset = H5I_INVALID_HID;
    int   rbuf[64];

    memset(&g_ctxcfg, 0, sizeof(g_ctxcfg));
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, H5P_DEFAULT)) < 0)
        goto error;
    if ((dset = H5Dopen2(file, dset_name, H5P_DEFAULT)) < 0)
        goto error;
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        goto error;
    for (int i = 0; i < 64; i++)
        if (rbuf[i] != i * 1000 + 7)
            goto error;
    if (g_ctxcfg.calls == 0 || g_ctxcfg.had_config != expect_config || g_ctxcfg.level != level ||
        !H5_DBL_ABS_EQUAL(g_ctxcfg.rate, rate))
        goto error;
    H5Dclose(dset);
    H5Fclose(file);
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Dclose(dset);
        H5Fclose(file);
    }
    H5E_END_TRY
    return -1;
}

/* Find STR in FILENAME (exactly once) and copy the 10 bytes before it:
 * ext_count(2) type(2) flags(1) reserved(1) length(4) */
static int
ctxcfg_block_header(const char *filename, const char *str, uint8_t hdr[10])
{
    FILE  *fp    = NULL;
    char  *buf   = NULL;
    long   fsize = 0, offset = -1;
    size_t nlen   = strlen(str);
    int    retval = -1;

    if (NULL == (fp = fopen(filename, "rb")))
        goto done;
    if (fseek(fp, 0, SEEK_END) != 0 || (fsize = ftell(fp)) < 0)
        goto done;
    rewind(fp);
    if (NULL == (buf = (char *)malloc((size_t)fsize)))
        goto done;
    if (fread(buf, 1, (size_t)fsize, fp) != (size_t)fsize)
        goto done;
    for (long i = 10; i + (long)nlen <= fsize; i++)
        if (0 == memcmp(buf + i, str, nlen)) {
            if (offset >= 0)
                goto done;
            offset = i - 10;
        }
    if (offset < 0)
        goto done;
    memcpy(hdr, buf + offset, 10);
    retval = 0;
done:
    if (fp)
        fclose(fp);
    free(buf);
    return retval;
}

/* -----------------------------------------------------------------------
 * The set_local callback of a filter outside the library, which updates its
 * cd_values with H5Pmodify_filter(), must not discard the stored string.
 * Tested with and without H5Z_FEAT_FILTER_CONFIG.
 * ---------------------------------------------------------------------- */
#define USERLOCAL_FILTER_ID    544
#define USERLOCALCFG_FILTER_ID 545
#define USERLOCAL_FILE         "tfilter2_userlocal.h5"

static herr_t
userlocal_set_local(hid_t dcpl_id, hid_t type_id, H5Z_filter_t id)
{
    unsigned flags     = 0;
    size_t   cd_nelmts = 0;
    unsigned cd_value  = (unsigned)H5Tget_size(type_id);
    char     pbuf[64];
    size_t   plen = 0;

    /* The string can be read from the callback */
    if (H5Pget_filter_params_by_idx(dcpl_id, 0, pbuf, sizeof(pbuf), &plen) < 0 ||
        strcmp(pbuf, CTXCFG_STR) != 0)
        return -1;
    if (H5Pget_filter_by_id2(dcpl_id, id, &flags, &cd_nelmts, NULL, 0, NULL, NULL) < 0)
        return -1;
    return H5Pmodify_filter(dcpl_id, id, flags, 1, &cd_value);
}

static herr_t
userlocal_plain_cb(hid_t dcpl_id, hid_t type_id, hid_t H5_ATTR_UNUSED space_id)
{
    return userlocal_set_local(dcpl_id, type_id, USERLOCAL_FILTER_ID);
}

static herr_t
userlocal_cfg_cb(hid_t dcpl_id, hid_t type_id, hid_t H5_ATTR_UNUSED space_id)
{
    return userlocal_set_local(dcpl_id, type_id, USERLOCALCFG_FILTER_ID);
}

/* Check the string and cd_values of DSET_NAME's filter */
static int
userlocal_check(hid_t file, const char *dset_name, H5Z_filter_t id)
{
    hid_t    dset = H5I_INVALID_HID, dcpl = H5I_INVALID_HID;
    unsigned flags     = 0;
    size_t   cd_nelmts = 1;
    unsigned cd_value  = 0;
    char     pbuf[64];
    size_t   plen = 0;
    herr_t   ret;

    if ((dset = H5Dopen2(file, dset_name, H5P_DEFAULT)) < 0 || (dcpl = H5Dget_create_plist(dset)) < 0)
        goto error;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0 || strcmp(pbuf, CTXCFG_STR) != 0)
        goto error;
    if (H5Pget_filter_by_id2(dcpl, id, &flags, &cd_nelmts, &cd_value, 0, NULL, NULL) < 0)
        goto error;
    if (cd_nelmts != 1 || cd_value != sizeof(int))
        goto error;

    /* Outside set_local, a raw edit still fails if the string is required */
    H5E_BEGIN_TRY
    {
        ret = H5Pmodify_filter(dcpl, id, flags, 1, &cd_value);
    }
    H5E_END_TRY
    if ((id == USERLOCALCFG_FILTER_ID) != (ret < 0))
        goto error;

    H5Pclose(dcpl);
    H5Dclose(dset);
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Dclose(dset);
    }
    H5E_END_TRY
    return -1;
}

static int
test_user_set_local_keeps_config(void)
{
    static const H5Z_class4_t plain_cls = {H5Z_CLASS_T_VERS_4,
                                           USERLOCAL_FILTER_ID,
                                           1,
                                           1,
                                           "user_set_local_filter",
                                           NULL,
                                           userlocal_plain_cb,
                                           ctxnocfg_filter_cb,
                                           0,
                                           ctxnocfg_set_config,
                                           NULL,
                                           NULL};
    static const H5Z_class4_t cfg_cls   = {H5Z_CLASS_T_VERS_4,
                                           USERLOCALCFG_FILTER_ID,
                                           1,
                                           1,
                                           "user_set_local_config_filter",
                                           NULL,
                                           userlocal_cfg_cb,
                                           ctxcfg_filter_cb,
                                           H5Z_FEAT_FILTER_CONFIG,
                                           NULL,
                                           NULL,
                                           NULL};
    static const H5Z_filter_t ids[2]    = {USERLOCAL_FILTER_ID, USERLOCALCFG_FILTER_ID};
    static const char        *names[2]  = {"plain", "cfg"};
    hid_t                     file = H5I_INVALID_HID, dcpl = H5I_INVALID_HID;
    hsize_t                   chunk[1] = {16};

    TESTING("H5Pmodify_filter in a user filter's set_local preserves the stored string");

    if (H5Zregister(&plain_cls) < 0 || H5Zregister(&cfg_cls) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(USERLOCAL_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    for (int i = 0; i < 2; i++) {
        H5Z_params_t p = H5Z_PARAMS_STR(CTXCFG_STR);

        if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0 || H5Pset_chunk(dcpl, 1, chunk) < 0)
            TEST_ERROR;
        if (H5Pappend_filter(dcpl, ids[i], H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
        if (ctxcfg_write_read(file, names[i], dcpl) < 0)
            TEST_ERROR;
        if (userlocal_check(file, names[i], ids[i]) < 0)
            TEST_ERROR;
        if (H5Pclose(dcpl) < 0)
            TEST_ERROR;
        dcpl = H5I_INVALID_HID;
    }
    if (H5Fclose(file) < 0)
        TEST_ERROR;

    /* The string was written to the file */
    if ((file = H5Fopen(USERLOCAL_FILE, H5F_ACC_RDONLY, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    for (int i = 0; i < 2; i++)
        if (userlocal_check(file, names[i], ids[i]) < 0)
            TEST_ERROR;
    if (H5Fclose(file) < 0)
        TEST_ERROR;
    file = H5I_INVALID_HID;
    if (ctxcfg_reread(USERLOCAL_FILE, "cfg", true, 7, 2.5) < 0)
        TEST_ERROR;

    if (H5Zunregister(USERLOCAL_FILTER_ID) < 0 || H5Zunregister(USERLOCALCFG_FILTER_ID) < 0)
        TEST_ERROR;
    HDremove(USERLOCAL_FILE);

    PASSED();
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Fclose(file);
        H5Zunregister(USERLOCAL_FILTER_ID);
        H5Zunregister(USERLOCALCFG_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

static int
test_filter_ctx(void)
{
    hid_t   file = H5I_INVALID_HID, dcpl = H5I_INVALID_HID, dcpl2 = H5I_INVALID_HID;
    hid_t   copy_file = H5I_INVALID_HID;
    hsize_t chunk[1]  = {16};
    uint8_t hdr[10];
    herr_t  ret;

    if (H5Zregister(&ctxcfg_cls) < 0 || H5Zregister(&ctxnocfg_cls) < 0)
        goto error;

    /* (a) the callback reads its configuration through the context */
    TESTING("filter context: H5Zctx_get_config() delivers the string (no set_config)");
    if ((file = H5Fcreate(CTXCFG_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0 || H5Pset_chunk(dcpl, 1, chunk) < 0)
        TEST_ERROR;
    {
        H5Z_params_t p = H5Z_PARAMS_STR(CTXCFG_STR);
        if (H5Pappend_filter(dcpl, CTXCFG_FILTER_ID, H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
    }
    memset(&g_ctxcfg, 0, sizeof(g_ctxcfg));
    if (ctxcfg_write_read(file, "cfg", dcpl) < 0)
        TEST_ERROR;
    if (g_ctxcfg.calls == 0 || !g_ctxcfg.had_config || g_ctxcfg.level != 7 ||
        !H5_DBL_ABS_EQUAL(g_ctxcfg.rate, 2.5))
        TEST_ERROR;
    PASSED();

    /* (f) raw path, no string: the context has no configuration */
    TESTING("filter context: entry without a string gets NULL and defaults");
    if ((dcpl2 = H5Pcreate(H5P_DATASET_CREATE)) < 0 || H5Pset_chunk(dcpl2, 1, chunk) < 0)
        TEST_ERROR;
    if (H5Pset_filter(dcpl2, CTXCFG_FILTER_ID, H5Z_FLAG_MANDATORY, 0, NULL) < 0)
        TEST_ERROR;
    memset(&g_ctxcfg, 0, sizeof(g_ctxcfg));
    if (ctxcfg_write_read(file, "raw", dcpl2) < 0)
        TEST_ERROR;
    if (g_ctxcfg.calls == 0 || g_ctxcfg.had_config || g_ctxcfg.level != 1 ||
        !H5_DBL_ABS_EQUAL(g_ctxcfg.rate, 1.0))
        TEST_ERROR;
    if (H5Pclose(dcpl2) < 0)
        TEST_ERROR;
    dcpl2 = H5I_INVALID_HID;
    PASSED();

    /* (b) a filter without the flag never sees the string */
    TESTING("filter context: filter without H5Z_FEAT_FILTER_CONFIG gets NULL");
    if ((dcpl2 = H5Pcreate(H5P_DATASET_CREATE)) < 0 || H5Pset_chunk(dcpl2, 1, chunk) < 0)
        TEST_ERROR;
    {
        H5Z_params_t p = H5Z_PARAMS_STR("level = 3");
        if (H5Pappend_filter(dcpl2, CTXNOCFG_FILTER_ID, H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
    }
    memset(&g_ctxnocfg, 0, sizeof(g_ctxnocfg));
    if (ctxcfg_write_read(file, "nocfg", dcpl2) < 0)
        TEST_ERROR;
    if (g_ctxnocfg.calls == 0 || g_ctxnocfg.had_config)
        TEST_ERROR;
    if (H5Pclose(dcpl2) < 0)
        TEST_ERROR;
    dcpl2 = H5I_INVALID_HID;
    PASSED();

    /* Copy the configured dataset to a second file before closing */
    if ((copy_file = H5Fcreate(CTXCFG_COPY_FILE, H5F_ACC_TRUNC, H5P_DEFAULT, H5P_DEFAULT)) < 0)
        goto error;
    if (H5Ocopy(file, "cfg", copy_file, "cfg", H5P_DEFAULT, H5P_DEFAULT) < 0)
        goto error;
    if (H5Fclose(copy_file) < 0 || H5Fclose(file) < 0)
        goto error;
    copy_file = file = H5I_INVALID_HID;

    /* (a, continued) configuration read back from disk and via H5Ocopy */
    TESTING("filter context: configuration comes from the file after reopen and H5Ocopy");
    if (ctxcfg_reread(CTXCFG_FILE, "cfg", true, 7, 2.5) < 0)
        TEST_ERROR;
    if (ctxcfg_reread(CTXCFG_COPY_FILE, "cfg", true, 7, 2.5) < 0)
        TEST_ERROR;
    if (ctxcfg_reread(CTXCFG_FILE, "raw", false, 1, 1.0) < 0)
        TEST_ERROR;
    PASSED();

    /* The string is the configuration, so H5Pequal() compares it */
    TESTING("filter context: H5Pequal() compares a required configuration");
    {
        H5Z_params_t same  = H5Z_PARAMS_STR("{ " CTXCFG_STR " }");
        H5Z_params_t other = H5Z_PARAMS_STR("level = 8, rate = 2.5");
        H5Z_params_t blank = H5Z_PARAMS_STR("");

        if ((dcpl2 = H5Pcopy(dcpl)) < 0 || H5Pequal(dcpl, dcpl2) <= 0)
            TEST_ERROR;
        if (H5Pmodify_filter_by_idx(dcpl2, 0, H5Z_FLAG_MANDATORY, &other) < 0)
            TEST_ERROR;
        if (H5Pequal(dcpl, dcpl2) != 0 || H5Pequal(dcpl2, dcpl) != 0)
            TEST_ERROR;
        if (H5Pmodify_filter_by_idx(dcpl2, 0, H5Z_FLAG_MANDATORY, &same) < 0)
            TEST_ERROR;
        if (H5Pequal(dcpl, dcpl2) <= 0)
            TEST_ERROR;
        if (H5Pmodify_filter_by_idx(dcpl2, 0, H5Z_FLAG_MANDATORY, &blank) < 0)
            TEST_ERROR;
        if (H5Pequal(dcpl, dcpl2) != 0 || H5Pequal(dcpl2, dcpl) != 0)
            TEST_ERROR;
        if (H5Pclose(dcpl2) < 0)
            TEST_ERROR;
        dcpl2 = H5I_INVALID_HID;
    }
    PASSED();

    /* cd_values hold the configuration of other filters */
    TESTING("filter context: H5Pequal() ignores the string of other filters");
    {
        H5Z_params_t p1 = H5Z_PARAMS_STR("level=6");
        H5Z_params_t p2 = H5Z_PARAMS_STR("level = 6");
        hid_t        dcpl3;
        htri_t       equal;

        if ((dcpl2 = H5Pcreate(H5P_DATASET_CREATE)) < 0 || (dcpl3 = H5Pcopy(dcpl2)) < 0)
            TEST_ERROR;
        if (H5Pappend_filter(dcpl2, CTXNOCFG_FILTER_ID, H5Z_FLAG_MANDATORY, &p1) < 0 ||
            H5Pappend_filter(dcpl3, CTXNOCFG_FILTER_ID, H5Z_FLAG_MANDATORY, &p2) < 0) {
            H5Pclose(dcpl3);
            TEST_ERROR;
        }
        equal = H5Pequal(dcpl2, dcpl3);
        if (H5Pclose(dcpl3) < 0 || equal <= 0)
            TEST_ERROR;
        if (H5Pclose(dcpl2) < 0)
            TEST_ERROR;
        dcpl2 = H5I_INVALID_HID;
    }
    PASSED();

    /* (e) the string is stored in a critical required-config block */
    TESTING("filter context: string stored in critical block type 0x0003");
    if (ctxcfg_block_header(CTXCFG_FILE, CTXCFG_STR, hdr) < 0)
        TEST_ERROR;
    if (hdr[0] != 1 || hdr[1] != 0) /* ext_count = 1          */
        TEST_ERROR;
    if (hdr[2] != 0x03 || hdr[3] != 0x00) /* type 0x0003            */
        TEST_ERROR;
    if (hdr[4] != 0x01) /* critical               */
        TEST_ERROR;
    if (hdr[6] != (uint8_t)strlen(CTXCFG_STR) || hdr[7] || hdr[8] || hdr[9])
        TEST_ERROR;
    /* An unflagged filter's string stays in the non-critical block */
    if (ctxcfg_block_header(CTXCFG_FILE, "level = 3", hdr) < 0)
        TEST_ERROR;
    if (hdr[2] != 0x01 || hdr[3] != 0x00 || hdr[4] != 0x00)
        TEST_ERROR;
    PASSED();

    /* (d) raw edits of a config-required entry are rejected */
    TESTING("filter context: raw cd_values edits of a required configuration are rejected");
    H5E_BEGIN_TRY
    {
        ret = H5Pmodify_filter(dcpl, CTXCFG_FILTER_ID, H5Z_FLAG_MANDATORY, 0, NULL);
    }
    H5E_END_TRY
    if (ret >= 0)
        TEST_ERROR;
    {
        unsigned     cd[1] = {1};
        H5Z_params_t p     = H5Z_PARAMS_RAW(1, cd);
        H5E_BEGIN_TRY
        {
            ret = H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
    }
    /* A string edit is allowed, and a bad string is still a syntax error */
    {
        H5Z_params_t p = H5Z_PARAMS_STR("level = 2, rate = 0.5");
        if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
    }
    {
        H5Z_params_t p = H5Z_PARAMS_STR("level = ");
        H5E_BEGIN_TRY
        {
            ret = H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
    }
    /* The required marking survives H5Pencode/H5Pdecode */
    {
        size_t nalloc = 0;
        void  *enc    = NULL;

        if (H5Pencode2(dcpl, NULL, &nalloc, H5P_DEFAULT) < 0 || NULL == (enc = malloc(nalloc)))
            TEST_ERROR;
        if (H5Pencode2(dcpl, enc, &nalloc, H5P_DEFAULT) < 0) {
            free(enc);
            TEST_ERROR;
        }
        dcpl2 = H5Pdecode(enc);
        free(enc);
        if (dcpl2 < 0)
            TEST_ERROR;
        H5E_BEGIN_TRY
        {
            ret = H5Pmodify_filter(dcpl2, CTXCFG_FILTER_ID, H5Z_FLAG_MANDATORY, 0, NULL);
        }
        H5E_END_TRY
        if (ret >= 0)
            TEST_ERROR;
        if (H5Pclose(dcpl2) < 0)
            TEST_ERROR;
        dcpl2 = H5I_INVALID_HID;
    }
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    if (H5Zunregister(CTXCFG_FILTER_ID) < 0 || H5Zunregister(CTXNOCFG_FILTER_ID) < 0)
        goto error;
    remove(CTXCFG_FILE);
    remove(CTXCFG_COPY_FILE);
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl2);
        H5Fclose(file);
        H5Fclose(copy_file);
        H5Zunregister(CTXCFG_FILTER_ID);
        H5Zunregister(CTXNOCFG_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pmodify_filter_by_idx
 *
 * Reuses the canon filter (CANON_FILTER_ID, one double "rate") so the
 * stored string and the recovered value can both be checked.
 * ---------------------------------------------------------------------- */
static int
test_modify_filter_by_idx(hid_t fapl)
{
    hid_t        dcpl = H5I_INVALID_HID, sid = H5I_INVALID_HID, file = H5I_INVALID_HID;
    hid_t        dset = H5I_INVALID_HID, dcpl_out = H5I_INVALID_HID;
    hsize_t      dims[2] = {8, 8};
    char         filename[1024];
    char         pbuf[H5Z_CONFIG_STRING_MAX + 1];
    size_t       plen      = 0;
    double       got       = 0.0;
    unsigned     flags_out = 0;
    unsigned     cd[8];
    size_t       cd_nelmts = 8;
    char         nm[64];
    unsigned     cfg = 0;
    H5Z_params_t p;

    if (H5Zregister(&canon_cls) < 0)
        TEST_ERROR;

    /* --- mod-01: STRING replaces cd_values and keeps a stored string --- */
    TESTING("H5Pmodify_filter_by_idx: string form replaces config in place");
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "rate = 2.5";
    if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 2.5") != 0)
        TEST_ERROR;
    if (canon_stored_double(dcpl, &got) < 0)
        TEST_ERROR;
    if (memcmp(&got, &(double){2.5}, sizeof(got)) != 0)
        TEST_ERROR;
    /* Position and filter ID unchanged, and still exactly one entry */
    if (H5Pget_nfilters(dcpl) != 1)
        TEST_ERROR;
    cd_nelmts = 8;
    if (H5Pget_filter2(dcpl, 0, &flags_out, &cd_nelmts, cd, sizeof(nm), nm, &cfg) != CANON_FILTER_ID)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- mod-02: canonicalization applies on the modify path too --- */
    TESTING("H5Pmodify_filter_by_idx: replacement string is canonicalized");
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "{ rate = 3.0 }";
    if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 3.0") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- mod-03: CDVALUES form clears the stored string --- */
    TESTING("H5Pmodify_filter_by_idx: cd_values form clears the stored string");
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;
    {
        double   v      = 4.5;
        unsigned raw[2] = {0, 0};

        memcpy(raw, &v, sizeof(v));
        p.type            = H5Z_PARAMS_CDVALUES;
        p.u.raw.cd_nelmts = 2;
        p.u.raw.cd_values = raw;
        if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) < 0)
            TEST_ERROR;
    }
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    /* Stored string gone -> get_config reconstruction, which uses %.16e */
    if (strcmp(pbuf, "rate = 4.5000000000000000e+00") != 0) {
        fprintf(stderr, "\n   got \"%s\"\n", pbuf);
        TEST_ERROR;
    }
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- mod-04: index addressing distinguishes duplicate filter IDs --- */
    TESTING("H5Pmodify_filter_by_idx: duplicate filter IDs addressed by index");
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "rate = 2.5";
    if (H5Pappend_filter(dcpl, CANON_FILTER_ID, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;
    if (H5Pget_nfilters(dcpl) != 2)
        TEST_ERROR;
    /* Edit the second entry only */
    p.u.str = "rate = 9.5";
    if (H5Pmodify_filter_by_idx(dcpl, 1, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 1.5") != 0) /* entry 0 untouched */
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl, 1, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 9.5") != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- mod-05: errors, and the entry survives a rejected edit --- */
    TESTING("H5Pmodify_filter_by_idx: errors leave the entry unchanged");
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;

    /* index out of range */
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "rate = 2.5";
    H5E_BEGIN_TRY
    {
        if (H5Pmodify_filter_by_idx(dcpl, 1, H5Z_FLAG_MANDATORY, &p) >= 0)
            TEST_ERROR;
    }
    H5E_END_TRY

    /* invalid flags */
    H5E_BEGIN_TRY
    {
        if (H5Pmodify_filter_by_idx(dcpl, 0, 0xFFFFFFFFu, &p) >= 0)
            TEST_ERROR;
    }
    H5E_END_TRY

    /* set_config rejects the string (canon_set_config fails a type mismatch) */
    p.u.str = "rate = \"not a number\"";
    H5E_BEGIN_TRY
    {
        if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) >= 0)
            TEST_ERROR;
    }
    H5E_END_TRY

    /* After every rejected edit the original configuration is intact */
    if (H5Pget_filter_params_by_idx(dcpl, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 1.5") != 0) {
        fprintf(stderr, "\n   entry was disturbed: \"%s\"\n", pbuf);
        TEST_ERROR;
    }
    if (canon_stored_double(dcpl, &got) < 0)
        TEST_ERROR;
    if (memcmp(&got, &(double){1.5}, sizeof(got)) != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl) < 0)
        TEST_ERROR;
    dcpl = H5I_INVALID_HID;
    PASSED();

    /* --- mod-06: the replacement string is what reaches the file --- */
    TESTING("H5Pmodify_filter_by_idx: replacement string persists, not the original");
    h5_fixname(FILENAME[1], fapl, filename, sizeof(filename));
    if ((dcpl = canon_make_dcpl("rate = 1.5")) < 0)
        TEST_ERROR;
    p.type  = H5Z_PARAMS_STRING;
    p.u.str = "rate = 7.25";
    if (H5Pmodify_filter_by_idx(dcpl, 0, H5Z_FLAG_MANDATORY, &p) < 0)
        TEST_ERROR;
    if ((sid = H5Screate_simple(2, dims, NULL)) < 0)
        TEST_ERROR;
    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dcreate2(file, "dset", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dclose(dset) < 0 || H5Pclose(dcpl) < 0 || H5Fclose(file) < 0)
        TEST_ERROR;
    dset = dcpl = file = H5I_INVALID_HID;

    /* Drop the plugin so only the stored string can answer */
    if (H5Zunregister(CANON_FILTER_ID) < 0)
        TEST_ERROR;
    if ((file = H5Fopen(filename, H5F_ACC_RDONLY, fapl)) < 0)
        TEST_ERROR;
    if ((dset = H5Dopen2(file, "dset", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if ((dcpl_out = H5Dget_create_plist(dset)) < 0)
        TEST_ERROR;
    if (H5Pget_filter_params_by_idx(dcpl_out, 0, pbuf, sizeof(pbuf), &plen) < 0)
        TEST_ERROR;
    if (strcmp(pbuf, "rate = 7.25") != 0) {
        fprintf(stderr, "\n   expected \"rate = 7.25\" in the file, got \"%s\"\n", pbuf);
        TEST_ERROR;
    }
    if (canon_stored_double(dcpl_out, &got) < 0)
        TEST_ERROR;
    if (memcmp(&got, &(double){7.25}, sizeof(got)) != 0)
        TEST_ERROR;
    if (H5Pclose(dcpl_out) < 0 || H5Dclose(dset) < 0 || H5Fclose(file) < 0 || H5Sclose(sid) < 0)
        TEST_ERROR;
    dcpl_out = dset = file = sid = H5I_INVALID_HID;
    if (H5Zregister(&canon_cls) < 0)
        TEST_ERROR;
    PASSED();

    if (H5Zunregister(CANON_FILTER_ID) < 0)
        TEST_ERROR;
    return 0;

error:
    H5E_BEGIN_TRY
    {
        H5Pclose(dcpl);
        H5Pclose(dcpl_out);
        H5Dclose(dset);
        H5Fclose(file);
        H5Sclose(sid);
        H5Zunregister(CANON_FILTER_ID);
    }
    H5E_END_TRY
    return -1;
}

int
main(void)
{
    hid_t fapl    = H5I_INVALID_HID;
    hid_t file    = H5I_INVALID_HID;
    int   nerrors = 0;
    char  filename[1024];

    h5_test_init();
    fapl = h5_fileaccess();

    h5_fixname(FILENAME[0], fapl, filename, sizeof(filename));

    if ((file = H5Fcreate(filename, H5F_ACC_TRUNC, H5P_DEFAULT, fapl)) < 0)
        goto error;

    /* Parser tests */
    nerrors += test_parser() < 0 ? 1 : 0;
    nerrors += test_config_handle() < 0 ? 1 : 0;
    nerrors += test_config_strict_input() < 0 ? 1 : 0;
    nerrors += test_config_limits() < 0 ? 1 : 0;
    nerrors += test_config_validate_more() < 0 ? 1 : 0;
    nerrors += test_config_accessor_errors() < 0 ? 1 : 0;
    nerrors += test_canonicalize_params() < 0 ? 1 : 0;
    nerrors += test_config_get_str_sizes() < 0 ? 1 : 0;
    nerrors += test_config_error_messages() < 0 ? 1 : 0;
    nerrors += test_config_locale() < 0 ? 1 : 0;

    /* H5Pappend_filter / H5Pget_filter_params_by_idx callback contracts */
    nerrors += test_callback_contracts() < 0 ? 1 : 0;
    nerrors += test_modify_filter_pattern() < 0 ? 1 : 0;
    nerrors += test_set_config_contract() < 0 ? 1 : 0;

    /* H5Z_class4_t registration and names */
    nerrors += test_filter_name_display() < 0 ? 1 : 0;
    nerrors += test_class4_name() < 0 ? 1 : 0;
    nerrors += test_name_id_fallback() < 0 ? 1 : 0;
    nerrors += test_filter_name_length_limit() < 0 ? 1 : 0;
    nerrors += test_filter_name_uniqueness() < 0 ? 1 : 0;
    nerrors += test_filter_class_info() < 0 ? 1 : 0;

    /* Additional H5Pappend_filter coverage */
    nerrors += test_empty_string_fast_path() < 0 ? 1 : 0;
    nerrors += test_cdvalues_path() < 0 ? 1 : 0;
    nerrors += test_cdvalues_null_check() < 0 ? 1 : 0;
    nerrors += test_cdvalues_no_name_pollution() < 0 ? 1 : 0;
    nerrors += test_canonical_name_persistence() < 0 ? 1 : 0;
    nerrors += test_config_string_max() < 0 ? 1 : 0;
    nerrors += test_config_string_max_boundary() < 0 ? 1 : 0;
    nerrors += test_set_get_config_callbacks() < 0 ? 1 : 0;

    /* Round-trip tests through the built-in filters */
    nerrors += test_roundtrip_deflate(file) < 0 ? 1 : 0;
    nerrors += test_roundtrip_shuffle(file) < 0 ? 1 : 0;
    nerrors += test_roundtrip_fletcher32(file) < 0 ? 1 : 0;
    nerrors += test_scaleoffset_params(file) < 0 ? 1 : 0;
    nerrors += test_scaleoffset_scale_factor_upper_bound() < 0 ? 1 : 0;
    nerrors += test_get_config_roundtrip() < 0 ? 1 : 0;

    /* Regression tests */
    nerrors += test_regression_filter2_appends() < 0 ? 1 : 0;

    /* filter2 context passthrough: dxpl_id, ndims, scaled */
    nerrors += test_filter2_context_passthrough(file) < 0 ? 1 : 0;

    /* Configuration strings in property lists, H5Pencode/H5Pdecode */
    nerrors += test_config_string_plist(fapl) < 0 ? 1 : 0;
    nerrors += test_config_string_pdecode_corrupted() < 0 ? 1 : 0;

    /* Configuration strings in the file (filter pipeline message version 3) */
    nerrors += test_config_string_ondisk(fapl) < 0 ? 1 : 0;
    nerrors += test_config_string_golden_file() < 0 ? 1 : 0;
    nerrors += test_config_string_ext_unknown_blocks() < 0 ? 1 : 0;
    nerrors += test_config_string_corrupted_decode() < 0 ? 1 : 0;
    nerrors += test_mixed_v2_v4_pipeline(fapl) < 0 ? 1 : 0;

    /* set_local keeps the stored string */
    nerrors += test_set_local_keeps_config(fapl) < 0 ? 1 : 0;

    /* Canonicalization of the stored configuration string */
    nerrors += test_config_canonicalization(fapl) < 0 ? 1 : 0;

    /* H5Pmodify_filter_by_idx */
    nerrors += test_modify_filter_by_idx(fapl) < 0 ? 1 : 0;

    /* Filter context and H5Z_FEAT_FILTER_CONFIG */
    nerrors += test_filter_ctx() < 0 ? 1 : 0;
    nerrors += test_user_set_local_keeps_config() < 0 ? 1 : 0;

    if (H5Fclose(file) < 0)
        goto error;
    file = H5I_INVALID_HID;

    h5_cleanup(FILENAME, fapl);

    /* Calls H5close(), which invalidates every open ID, so it runs last */
    nerrors += test_config_ownership() < 0 ? 1 : 0;

    if (nerrors)
        goto error;

    printf("All tfilter2 tests passed.\n");
    return EXIT_SUCCESS;

error:
    puts("***** TFILTER2 TESTS FAILED *****");
    H5E_BEGIN_TRY
    {
        H5Fclose(file);
        H5Pclose(fapl);
    }
    H5E_END_TRY
    return EXIT_FAILURE;
}

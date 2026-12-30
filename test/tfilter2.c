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
 *   - Typed TOML accessor functions (H5Zconfig_get_int, _get_str, etc.)
 *   - The parsed-config handle, key validation, input limits and locale
 *   - H5Z_class4_t registration, canonical names and H5Zget_filter_class_info
 *   - The H5Z_func2_t extended filter callback
 *   - Regression: existing H5Pset_filter still works
 */

#include "h5test.h"

/*
 * This file needs to access private routines from the H5Z package.
 */
#define H5Z_FRIEND /*suppress error about including H5Zpkg      */
#include "H5Zpkg.h"

#include <locale.h>

static const char *FILENAME[] = {"tfilter2", NULL};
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
 * Round-trip tests: write and read a chunked dataset through the built-in
 * filters, which are registered as H5Z_class4_t and run through filter2
 * ---------------------------------------------------------------------- */

/* Shared helper: create dataset with H5Pset_filter, write wbuf, read back
 * into rbuf, verify every element matches.  Returns SUCCEED or FAIL. */
static herr_t
h5_run_filter_roundtrip(hid_t file, const char *dset_name, hsize_t *dims, hsize_t *chunks, int ndims,
                        H5Z_filter_t filter_id, size_t cd_nelmts, const unsigned cd_values[], int *wbuf,
                        int *rbuf, size_t total_elements)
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
    if (H5Pset_filter(dcpl, filter_id, 0, cd_nelmts, cd_values) < 0)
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
    hsize_t  dims[2]    = {32, 32};
    hsize_t  chunks[2]  = {8, 8};
    unsigned cd_vals[1] = {6}; /* deflate level 6 */
    int     *wbuf       = NULL;
    int     *rbuf       = NULL;
    int      i;

    TESTING("Round-trip: deflate level 6 write/read");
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
    if (h5_run_filter_roundtrip(file, "deflate_rt", dims, chunks, 2, H5Z_FILTER_DEFLATE, 1, cd_vals, wbuf,
                                rbuf, 32 * 32) < 0)
        TEST_ERROR;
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
    if (h5_run_filter_roundtrip(file, "shuffle_rt", dims, chunks, 1, H5Z_FILTER_SHUFFLE, 0, NULL, wbuf, rbuf,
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
    if (h5_run_filter_roundtrip(file, "fletcher32_rt", dims, chunks, 1, H5Z_FILTER_FLETCHER32, 0, NULL, wbuf,
                                rbuf, 32) < 0)
        TEST_ERROR;
    PASSED();
    return 0;
error:
    return -1;
}

/* -----------------------------------------------------------------------
 * Regression tests: existing H5Pset_filter still works correctly
 * ---------------------------------------------------------------------- */
static int
test_regression_old_api(hid_t file)
{
    hid_t    dset = H5I_INVALID_HID, dcpl = H5I_INVALID_HID;
    hid_t    sid        = H5I_INVALID_HID;
    hsize_t  dims[1]    = {32};
    hsize_t  chunks[1]  = {8};
    unsigned cd_vals[1] = {5}; /* deflate level 5 */
    int      wbuf[32], rbuf[32];
    int      i;

    TESTING("Regression: H5Pset_filter (old API) still works");

    if (H5Zfilter_avail(H5Z_FILTER_DEFLATE) <= 0) {
        SKIPPED();
        puts("    deflate filter not available");
        return 0;
    }

    for (i = 0; i < 32; i++)
        wbuf[i] = i + 100;

    if ((sid = H5Screate_simple(1, dims, NULL)) < 0)
        TEST_ERROR;
    if ((dcpl = H5Pcreate(H5P_DATASET_CREATE)) < 0)
        TEST_ERROR;
    if (H5Pset_chunk(dcpl, 1, chunks) < 0)
        TEST_ERROR;
    if (H5Pset_filter(dcpl, H5Z_FILTER_DEFLATE, 0, 1, cd_vals) < 0)
        TEST_ERROR;

    if ((dset = H5Dcreate2(file, "old_api_rt", H5T_NATIVE_INT, sid, H5P_DEFAULT, dcpl, H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dwrite(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, wbuf) < 0)
        TEST_ERROR;

    H5Dclose(dset);
    dset = H5I_INVALID_HID;

    if ((dset = H5Dopen2(file, "old_api_rt", H5P_DEFAULT)) < 0)
        TEST_ERROR;
    if (H5Dread(dset, H5T_NATIVE_INT, H5S_ALL, H5S_ALL, H5P_DEFAULT, rbuf) < 0)
        TEST_ERROR;
    for (i = 0; i < 32; i++)
        if (rbuf[i] != wbuf[i])
            TEST_ERROR;

    H5Dclose(dset);
    H5Sclose(sid);
    H5Pclose(dcpl);
    PASSED();
    return 0;

error:
    if (dset != H5I_INVALID_HID)
        H5Dclose(dset);
    if (sid != H5I_INVALID_HID)
        H5Sclose(sid);
    if (dcpl != H5I_INVALID_HID)
        H5Pclose(dcpl);
    return -1;
}

/* -----------------------------------------------------------------------
 * H5Pget_filter_by_id2 reports a class4 filter's registered name
 * ---------------------------------------------------------------------- */

#define TITLE_FILTER_ID 512

static size_t
title_filter_func(unsigned int flags, size_t cd_nelmts, const unsigned int *cd_values,
                  const H5Z_filter_ctx_t H5_ATTR_UNUSED *ctx, hid_t H5_ATTR_UNUSED dxpl_id,
                  const hsize_t H5_ATTR_UNUSED *scaled, size_t H5_ATTR_UNUSED ndims, size_t nbytes,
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
                 const hsize_t H5_ATTR_UNUSED *scaled, size_t H5_ATTR_UNUSED ndims, size_t nbytes,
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
                      const hsize_t H5_ATTR_UNUSED *scaled, size_t H5_ATTR_UNUSED ndims, size_t nbytes,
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
 * H5Z_func2_t receives the right dxpl_id, scaled and ndims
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
                  const H5Z_filter_ctx_t *ctx, hid_t dxpl_id, const hsize_t *scaled, size_t ndims,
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

    TESTING("filter2 context passthrough: dxpl_id/scaled/ndims on write");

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

    TESTING("filter2 context passthrough: dxpl_id/scaled/ndims on read");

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

    /* H5Z_class4_t registration and canonical names */
    nerrors += test_filter_name_display() < 0 ? 1 : 0;
    nerrors += test_class4_name() < 0 ? 1 : 0;
    nerrors += test_name_id_fallback() < 0 ? 1 : 0;
    nerrors += test_filter_name_length_limit() < 0 ? 1 : 0;
    nerrors += test_filter_name_uniqueness() < 0 ? 1 : 0;
    nerrors += test_filter_class_info() < 0 ? 1 : 0;

    /* Round-trip tests through the built-in filters */
    nerrors += test_roundtrip_deflate(file) < 0 ? 1 : 0;
    nerrors += test_roundtrip_shuffle(file) < 0 ? 1 : 0;
    nerrors += test_roundtrip_fletcher32(file) < 0 ? 1 : 0;

    /* Regression tests */
    nerrors += test_regression_old_api(file) < 0 ? 1 : 0;

    /* filter2 context passthrough: dxpl_id, scaled, ndims */
    nerrors += test_filter2_context_passthrough(file) < 0 ? 1 : 0;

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

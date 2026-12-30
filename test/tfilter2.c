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
 */

#include "h5test.h"

/*
 * This file needs to access private routines from the H5Z package.
 */
#define H5Z_FRIEND /*suppress error about including H5Zpkg      */
#include "H5Zpkg.h"

#include <locale.h>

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

int
main(void)
{
    int nerrors = 0;

    h5_test_init();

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

    /* Calls H5close(), which invalidates every open ID, so it runs last */
    nerrors += test_config_ownership() < 0 ? 1 : 0;

    if (nerrors)
        goto error;

    printf("All tfilter2 tests passed.\n");
    return EXIT_SUCCESS;

error:
    puts("***** TFILTER2 TESTS FAILED *****");
    return EXIT_FAILURE;
}

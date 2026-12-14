/*
 * ts_shim.c: optional tree-sitter bridge for the Generix syntax engine.
 *
 * Built as build/libgenerix_ts.so and loaded by lisp/syntax-engine.lisp when
 * it is present. Nothing else in Generix needs it: without this library, or
 * without a grammar, the Lisp side uses its own scanners.
 *
 * Grammars are not linked in. generix_ts_load_grammar() opens a grammar
 * library at run time and returns NULL when it is missing or unusable.
 *
 * A highlight run writes flat (start_byte, end_byte, kind_id) records into a
 * buffer the caller owns. It allocates nothing per token. The records come in
 * the order the query cursor yields them, and they may overlap: the caller
 * sorts them by start, widest first, and lets the later record win.
 *
 * Kind ids are fixed (see kind_names below) and are checked by the Lisp side
 * against its own table through generix_ts_kind_name().
 */
#define _POSIX_C_SOURCE 200809L

#include <dlfcn.h>
#include <regex.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <tree_sitter/api.h>

#define GENERIX_TS_ABI 1u
#define KIND_SKIP UINT32_MAX

enum {
    KIND_PLAIN = 0,
    KIND_KEYWORD,
    KIND_FUNCTION,
    KIND_TYPE,
    KIND_STRING,
    KIND_COMMENT,
    KIND_NUMBER,
    KIND_CONSTANT,
    KIND_OPERATOR,
    KIND_PUNCTUATION,
    KIND_HEADING,
    KIND_BOLD,
    KIND_LINK,
    KIND_CHECKBOX_OPEN,
    KIND_CHECKBOX_DONE,
    KIND_DIRECTIVE,
    KIND_COUNT
};

static const char *const kind_names[KIND_COUNT] = {
    "plain",   "keyword",  "function", "type",        "string",  "comment",
    "number",  "constant", "operator", "punctuation", "heading", "bold",
    "link",    "checkbox-open", "checkbox-done", "directive",
};

typedef struct GenerixTsSpan {
    uint32_t start_byte;
    uint32_t end_byte;
    uint32_t kind_id;
} GenerixTsSpan;

/* A parsed tree with its own copy of the source, which predicates read. */
typedef struct GenerixTsTree {
    TSTree *tree;
    char *text;
    uint32_t length;
} GenerixTsTree;

typedef enum {
    PRED_EQ,       /* capture text equals a string or another capture */
    PRED_MATCH,    /* capture text matches a regular expression */
    PRED_ANY_OF,   /* capture text is one of the strings */
    PRED_CONTAINS, /* capture text contains one of the strings */
} PredOp;

typedef struct {
    PredOp op;
    bool negate;      /* the not- form */
    bool any;         /* the any- form: one capture is enough */
    bool has_regex;
    uint32_t capture; /* the capture the predicate tests */
    const TSQueryPredicateStep *args; /* the steps after the capture */
    uint32_t arg_count;
    regex_t regex;
} Predicate;

typedef struct GenerixTsQuery {
    TSQuery *query;
    TSQueryCursor *cursor;
    const TSLanguage *language;
    uint32_t capture_count;
    uint32_t *capture_kinds;
    uint32_t pattern_count;
    uint32_t *pattern_first; /* pattern_count + 1 offsets into predicates */
    bool *pattern_disabled;  /* a predicate this shim cannot evaluate */
    Predicate *predicates;
    uint32_t predicate_count;
} GenerixTsQuery;

/* --------------------------------------------------------------------------
 * The interface. Lisp binds these names (lisp/syntax-engine.lisp).
 * -------------------------------------------------------------------------- */

uint32_t generix_ts_abi(void);
uint32_t generix_ts_version(void);
uint32_t generix_ts_min_version(void);
const char *generix_ts_last_error(void);
uint32_t generix_ts_kind_count(void);
const char *generix_ts_kind_name(uint32_t kind_id);
int32_t generix_ts_capture_kind(const char *capture_name);

const TSLanguage *generix_ts_load_grammar(const char *so_path, const char *symbol_name);
uint32_t generix_ts_language_version(const TSLanguage *language);

TSParser *generix_ts_parser_new(void);
void generix_ts_parser_free(TSParser *parser);
int generix_ts_parser_set_language(TSParser *parser, const TSLanguage *language);
GenerixTsTree *generix_ts_parser_parse_utf8(TSParser *parser, const char *text, uint32_t length);
void generix_ts_tree_free(GenerixTsTree *tree);
int generix_ts_tree_has_error(const GenerixTsTree *tree);

GenerixTsQuery *generix_ts_query_new(const TSLanguage *language, const char *source,
                                     uint32_t length);
void generix_ts_query_free(GenerixTsQuery *query);
int32_t generix_ts_query_run(GenerixTsQuery *query, const GenerixTsTree *tree, uint32_t start_byte,
                             uint32_t end_byte, GenerixTsSpan *out_spans, uint32_t max_spans);
int32_t generix_ts_query_highlights(const GenerixTsTree *tree, const TSLanguage *lang,
                                    const char *query_src, GenerixTsSpan *out_spans,
                                    uint32_t max_spans);

static _Thread_local char last_error[256];

static void set_error(const char *message, const char *detail)
{
    if (detail && detail[0])
        snprintf(last_error, sizeof last_error, "%s: %s", message, detail);
    else
        snprintf(last_error, sizeof last_error, "%s", message);
}

/* --------------------------------------------------------------------------
 * Versions and kinds
 * -------------------------------------------------------------------------- */

/* The revision of this shim's own interface. */
uint32_t generix_ts_abi(void)
{
    return GENERIX_TS_ABI;
}

/* The newest grammar ABI the tree-sitter runtime accepts. */
uint32_t generix_ts_version(void)
{
    return TREE_SITTER_LANGUAGE_VERSION;
}

/* The oldest grammar ABI the tree-sitter runtime accepts. */
uint32_t generix_ts_min_version(void)
{
    return TREE_SITTER_MIN_COMPATIBLE_LANGUAGE_VERSION;
}

/* The message of the last failed call on this thread, or "". */
const char *generix_ts_last_error(void)
{
    return last_error;
}

uint32_t generix_ts_kind_count(void)
{
    return KIND_COUNT;
}

const char *generix_ts_kind_name(uint32_t kind_id)
{
    return kind_id < KIND_COUNT ? kind_names[kind_id] : NULL;
}

/* Capture names, most specific first. A name matches an entry when it is the
 * entry or starts with the entry and a dot. The name of a kind itself also
 * matches (see kind_for_capture). Names that match nothing (spell, conceal,
 * local.*, injection.*, private _names) are not highlights. */
static const struct {
    const char *prefix;
    uint32_t kind;
} capture_kinds[] = {
    {"comment", KIND_COMMENT},
    {"string.escape", KIND_CONSTANT},
    {"string.special.url", KIND_LINK},
    {"string", KIND_STRING},
    {"character.special", KIND_CONSTANT},
    {"character", KIND_STRING},
    {"char", KIND_STRING},
    {"escape", KIND_CONSTANT},
    {"number", KIND_NUMBER},
    {"float", KIND_NUMBER},
    {"constant.numeric", KIND_NUMBER},
    {"boolean", KIND_CONSTANT},
    {"constant", KIND_CONSTANT},
    {"variable.builtin", KIND_CONSTANT},
    {"variable", KIND_PLAIN},
    {"property", KIND_PLAIN},
    {"field", KIND_PLAIN},
    {"parameter", KIND_PLAIN},
    {"label", KIND_CONSTANT},
    {"symbol", KIND_CONSTANT},
    {"keyword.directive", KIND_DIRECTIVE},
    {"keyword.import", KIND_DIRECTIVE},
    {"keyword", KIND_KEYWORD},
    {"conditional", KIND_KEYWORD},
    {"repeat", KIND_KEYWORD},
    {"exception", KIND_KEYWORD},
    {"storageclass", KIND_KEYWORD},
    {"tag", KIND_KEYWORD},
    {"include", KIND_DIRECTIVE},
    {"preproc", KIND_DIRECTIVE},
    {"define", KIND_DIRECTIVE},
    {"attribute", KIND_DIRECTIVE},
    {"function", KIND_FUNCTION},
    {"method", KIND_FUNCTION},
    {"constructor", KIND_FUNCTION},
    {"type", KIND_TYPE},
    {"namespace", KIND_TYPE},
    {"module", KIND_TYPE},
    {"operator", KIND_OPERATOR},
    {"punctuation", KIND_PUNCTUATION},
    {"delimiter", KIND_PUNCTUATION},
    {"markup.heading", KIND_HEADING},
    {"text.title", KIND_HEADING},
    {"title", KIND_HEADING},
    {"markup.strong", KIND_BOLD},
    {"markup.bold", KIND_BOLD},
    {"markup.italic", KIND_BOLD},
    {"text.strong", KIND_BOLD},
    {"text.emphasis", KIND_BOLD},
    {"markup.link", KIND_LINK},
    {"text.uri", KIND_LINK},
    {"text.reference", KIND_LINK},
    {"markup.list.checked", KIND_CHECKBOX_DONE},
    {"markup.list.unchecked", KIND_CHECKBOX_OPEN},
    {"text.todo.checked", KIND_CHECKBOX_DONE},
    {"text.todo.unchecked", KIND_CHECKBOX_OPEN},
    {"markup.list", KIND_PUNCTUATION},
    {"markup.raw", KIND_STRING},
    {"text.literal", KIND_STRING},
    {"markup.quote", KIND_COMMENT},
    {"none", KIND_PLAIN},
    {"embedded", KIND_PLAIN},
};

static uint32_t kind_for_capture(const char *name, uint32_t length)
{
    /* A kind's own name is always a capture for it: @bold, @checkbox-done. */
    for (uint32_t kind = 0; kind < KIND_COUNT; kind++)
        if (strlen(kind_names[kind]) == length && memcmp(name, kind_names[kind], length) == 0)
            return kind;
    for (size_t i = 0; i < sizeof capture_kinds / sizeof capture_kinds[0]; i++) {
        size_t n = strlen(capture_kinds[i].prefix);
        if (length >= n && memcmp(name, capture_kinds[i].prefix, n) == 0 &&
            (length == n || name[n] == '.'))
            return capture_kinds[i].kind;
    }
    return KIND_SKIP;
}

/* The kind id a capture name maps to, or -1 when it is not a highlight. */
int32_t generix_ts_capture_kind(const char *capture_name)
{
    if (!capture_name)
        return -1;
    uint32_t kind = kind_for_capture(capture_name, (uint32_t)strlen(capture_name));
    return kind == KIND_SKIP ? -1 : (int32_t)kind;
}

/* --------------------------------------------------------------------------
 * Grammars
 * -------------------------------------------------------------------------- */

/* Open the grammar library SO_PATH and call SYMBOL_NAME (tree_sitter_<lang>)
 * in it. Returns the language, or NULL when the library or the symbol is
 * missing or the grammar's ABI is outside what the runtime accepts. A loaded
 * grammar stays loaded for the life of the process. */
const TSLanguage *generix_ts_load_grammar(const char *so_path, const char *symbol_name)
{
    last_error[0] = '\0';
    if (!so_path || !so_path[0] || !symbol_name || !symbol_name[0]) {
        set_error("grammar path and symbol name are required", NULL);
        return NULL;
    }
    void *handle = dlopen(so_path, RTLD_NOW | RTLD_LOCAL);
    if (!handle) {
        const char *why = dlerror();
        set_error("cannot open grammar", why ? why : so_path);
        return NULL;
    }
    /* POSIX defines this conversion for dlsym results; ISO C does not. */
    const TSLanguage *(*entry)(void) = NULL;
    void *symbol = dlsym(handle, symbol_name);
    if (!symbol) {
        set_error("grammar has no symbol", symbol_name);
        dlclose(handle);
        return NULL;
    }
    memcpy(&entry, &symbol, sizeof entry);
    const TSLanguage *language = entry();
    if (!language) {
        set_error("grammar returned no language", symbol_name);
        dlclose(handle);
        return NULL;
    }
    uint32_t abi = ts_language_abi_version(language);
    if (abi < TREE_SITTER_MIN_COMPATIBLE_LANGUAGE_VERSION || abi > TREE_SITTER_LANGUAGE_VERSION) {
        char detail[96];
        snprintf(detail, sizeof detail, "%s has ABI %u, the runtime accepts %u to %u", symbol_name,
                 abi, (unsigned)TREE_SITTER_MIN_COMPATIBLE_LANGUAGE_VERSION,
                 (unsigned)TREE_SITTER_LANGUAGE_VERSION);
        set_error("incompatible grammar", detail);
        dlclose(handle);
        return NULL;
    }
    return language;
}

/* The ABI version of a loaded grammar, or 0 for NULL. */
uint32_t generix_ts_language_version(const TSLanguage *language)
{
    return language ? ts_language_abi_version(language) : 0;
}

/* --------------------------------------------------------------------------
 * Parsers and trees
 * -------------------------------------------------------------------------- */

TSParser *generix_ts_parser_new(void)
{
    return ts_parser_new();
}

void generix_ts_parser_free(TSParser *parser)
{
    if (parser)
        ts_parser_delete(parser);
}

/* Returns 1 when PARSER now parses LANGUAGE, 0 otherwise. */
int generix_ts_parser_set_language(TSParser *parser, const TSLanguage *language)
{
    last_error[0] = '\0';
    if (!parser || !language) {
        set_error("parser and language are required", NULL);
        return 0;
    }
    if (!ts_parser_set_language(parser, language)) {
        set_error("the parser refused the language", NULL);
        return 0;
    }
    return 1;
}

/* Parse LENGTH bytes of UTF-8. The tree keeps its own copy of the text, so
 * the caller may free TEXT at once. Returns NULL when the parser has no
 * language or memory runs out. */
GenerixTsTree *generix_ts_parser_parse_utf8(TSParser *parser, const char *text, uint32_t length)
{
    last_error[0] = '\0';
    if (!parser || (!text && length)) {
        set_error("parser and text are required", NULL);
        return NULL;
    }
    GenerixTsTree *result = malloc(sizeof *result);
    char *copy = malloc((size_t)length + 1);
    if (!result || !copy) {
        free(result);
        free(copy);
        set_error("out of memory", NULL);
        return NULL;
    }
    if (length)
        memcpy(copy, text, length);
    copy[length] = '\0';
    TSTree *tree = ts_parser_parse_string(parser, NULL, copy, length);
    if (!tree) {
        free(result);
        free(copy);
        set_error("the parser produced no tree (is a language set?)", NULL);
        return NULL;
    }
    result->tree = tree;
    result->text = copy;
    result->length = length;
    return result;
}

void generix_ts_tree_free(GenerixTsTree *tree)
{
    if (!tree)
        return;
    ts_tree_delete(tree->tree);
    free(tree->text);
    free(tree);
}

/* 1 when the tree contains a syntax error, 0 otherwise. */
int generix_ts_tree_has_error(const GenerixTsTree *tree)
{
    return tree && ts_node_has_error(ts_tree_root_node(tree->tree)) ? 1 : 0;
}

/* --------------------------------------------------------------------------
 * Predicates. The tree-sitter library parses them and leaves evaluation to
 * the caller. A pattern with a predicate this file does not know never
 * matches: no colour is better than colouring every identifier.
 * -------------------------------------------------------------------------- */

typedef struct {
    char *data;
    size_t length;
    size_t capacity;
    bool failed;
} Buffer;

static void buffer_put(Buffer *buffer, const char *text, size_t n)
{
    if (buffer->failed)
        return;
    if (buffer->length + n + 1 > buffer->capacity) {
        size_t capacity = (buffer->length + n + 1) * 2;
        char *data = realloc(buffer->data, capacity);
        if (!data) {
            buffer->failed = true;
            return;
        }
        buffer->data = data;
        buffer->capacity = capacity;
    }
    memcpy(buffer->data + buffer->length, text, n);
    buffer->length += n;
    buffer->data[buffer->length] = '\0';
}

static void buffer_puts(Buffer *buffer, const char *text)
{
    buffer_put(buffer, text, strlen(text));
}

/* The POSIX bracket contents for a class letter, or NULL. */
static const char *class_body(char letter)
{
    switch (letter) {
    case 'd': return "0-9";
    case 'w': return "A-Za-z0-9_";
    case 's': return " \t\n\r\f\v";
    case 'a': return "A-Za-z";
    case 'l': return "a-z";
    case 'u': return "A-Z";
    case 'x': return "0-9A-Fa-f";
    default:  return NULL;
    }
}

/* Rewrite a query regular expression as a POSIX extended one. Queries are
 * written for the Rust regex crate (ESCAPE is a backslash) or as Lua patterns
 * (ESCAPE is a percent sign). Returns a malloc'd string, or NULL for a
 * construct with no POSIX form. */
static char *translate_regex(const char *source, uint32_t length, char escape)
{
    Buffer out = {0};
    bool lua = escape == '%';
    bool in_bracket = false;
    bool dash_last = false, caret_last = false;
    size_t bracket_start = 0;

    buffer_puts(&out, "");
    for (uint32_t i = 0; i < length && !out.failed; i++) {
        char c = source[i];
        if (c == '\0')
            goto unsupported;
        if (c == escape) {
            if (++i >= length)
                goto unsupported;
            char e = source[i];
            const char *body = class_body(e);
            if (lua && (e == 'w'))
                body = "A-Za-z0-9";
            if (!lua && (e == 'a' || e == 'l' || e == 'u' || e == 'x'))
                body = NULL;
            if (body) {
                if (!in_bracket)
                    buffer_puts(&out, "[");
                buffer_puts(&out, body);
                if (!in_bracket)
                    buffer_puts(&out, "]");
            } else if (!lua && !in_bracket && (e == 'D' || e == 'W' || e == 'S')) {
                buffer_puts(&out, "[^");
                buffer_puts(&out, class_body((char)(e - 'A' + 'a')));
                buffer_puts(&out, "]");
            } else if (!lua && (e == 'n' || e == 't' || e == 'r')) {
                buffer_put(&out, e == 'n' ? "\n" : e == 't' ? "\t" : "\r", 1);
            } else if (!lua && !in_bracket && e == 'b') {
                buffer_puts(&out, "\\b");
            } else if ((e >= '0' && e <= '9') || (e >= 'A' && e <= 'Z') || (e >= 'a' && e <= 'z')) {
                goto unsupported; /* \p{..}, \x41, %b(), back references, ... */
            } else if (in_bracket) {
                /* A backslash is an ordinary character inside POSIX brackets. */
                if (e == ']')
                    goto unsupported;
                else if (e == '-')
                    dash_last = true;
                else if (e == '^')
                    caret_last = true;
                else
                    buffer_put(&out, &e, 1);
            } else {
                buffer_puts(&out, "\\");
                buffer_put(&out, &e, 1);
            }
            continue;
        }
        if (in_bracket) {
            if (c == ']' && out.length > bracket_start) {
                if (caret_last)
                    buffer_puts(&out, "^");
                if (dash_last)
                    buffer_puts(&out, "-");
                buffer_puts(&out, "]");
                in_bracket = false;
            } else if (c == '[' && i + 1 < length && source[i + 1] == ':') {
                goto unsupported; /* nested classes differ between dialects */
            } else {
                buffer_put(&out, &c, 1);
                if (c == '^' && out.length == bracket_start + 1)
                    bracket_start++;
            }
            continue;
        }
        if (c == '[') {
            in_bracket = true;
            dash_last = caret_last = false;
            buffer_puts(&out, "[");
            bracket_start = out.length;
        } else if (c == '(' && i + 1 < length && source[i + 1] == '?') {
            goto unsupported; /* groups with flags, lookaround */
        } else if (lua && c == '-') {
            goto unsupported; /* Lua's lazy repetition */
        } else if (lua && (c == '|' || c == '{' || c == '}' || c == '\\')) {
            buffer_puts(&out, "\\"); /* ordinary characters in a Lua pattern */
            buffer_put(&out, &c, 1);
        } else {
            buffer_put(&out, &c, 1);
        }
    }
    if (in_bracket || out.failed)
        goto unsupported;
    return out.data;

unsupported:
    free(out.data);
    return NULL;
}

static bool name_is(const char *name, uint32_t length, const char *expected)
{
    return strlen(expected) == length && memcmp(name, expected, length) == 0;
}

/* Fill PREDICATE from one parsed predicate. Returns 1 when it was stored,
 * 0 when the predicate needs no evaluation, -1 when it cannot be evaluated. */
static int build_predicate(const TSQuery *query, const TSQueryPredicateStep *steps, uint32_t count,
                           Predicate *predicate)
{
    if (count == 0 || steps[0].type != TSQueryPredicateStepTypeString)
        return -1;
    uint32_t length = 0;
    const char *name = ts_query_string_value_for_id(query, steps[0].value_id, &length);
    if (!name || length == 0)
        return -1;
    /* Directives (#set! ...) and property tests carry no text condition. */
    if (name[length - 1] == '!' || name_is(name, length, "is?") || name_is(name, length, "is-not?"))
        return 0;

    memset(predicate, 0, sizeof *predicate);
    bool lua = false;
    /* any-of? and not-any-of? are whole names; elsewhere any- and not- are
     * prefixes: any-eq?, not-match?, any-not-eq? */
    if (name_is(name, length, "any-of?") || name_is(name, length, "not-any-of?")) {
        predicate->op = PRED_ANY_OF;
        predicate->negate = name[0] == 'n';
    } else {
        if (length > 4 && memcmp(name, "any-", 4) == 0) {
            predicate->any = true;
            name += 4;
            length -= 4;
        }
        if (length > 4 && memcmp(name, "not-", 4) == 0) {
            predicate->negate = true;
            name += 4;
            length -= 4;
        }
        if (name_is(name, length, "eq?"))
            predicate->op = PRED_EQ;
        else if (name_is(name, length, "match?"))
            predicate->op = PRED_MATCH;
        else if (name_is(name, length, "lua-match?")) {
            predicate->op = PRED_MATCH;
            lua = true;
        } else if (name_is(name, length, "contains?"))
            predicate->op = PRED_CONTAINS;
        else
            return -1;
    }

    if (count < 3 || steps[1].type != TSQueryPredicateStepTypeCapture)
        return -1;
    predicate->capture = steps[1].value_id;
    predicate->args = steps + 2;
    predicate->arg_count = count - 2;

    switch (predicate->op) {
    case PRED_EQ:
        if (predicate->arg_count != 1)
            return -1;
        break;
    case PRED_MATCH: {
        if (predicate->arg_count != 1 || predicate->args[0].type != TSQueryPredicateStepTypeString)
            return -1;
        uint32_t n = 0;
        const char *source = ts_query_string_value_for_id(query, predicate->args[0].value_id, &n);
        char *pattern = source ? translate_regex(source, n, lua ? '%' : '\\') : NULL;
        if (!pattern)
            return -1;
        int failed = regcomp(&predicate->regex, pattern, REG_EXTENDED | REG_NOSUB);
        free(pattern);
        if (failed)
            return -1;
        predicate->has_regex = true;
        break;
    }
    case PRED_ANY_OF:
    case PRED_CONTAINS:
        for (uint32_t i = 0; i < predicate->arg_count; i++)
            if (predicate->args[i].type != TSQueryPredicateStepTypeString)
                return -1;
        break;
    }
    return 1;
}

static bool contains(const char *text, uint32_t length, const char *needle, uint32_t n)
{
    if (n == 0)
        return true;
    for (uint32_t i = 0; i + n <= length; i++)
        if (memcmp(text + i, needle, n) == 0)
            return true;
    return false;
}

static bool regex_matches(const regex_t *regex, const char *text, uint32_t length)
{
#ifdef REG_STARTEND
    regmatch_t range = {.rm_so = 0, .rm_eo = (regoff_t)length};
    return regexec(regex, text, 1, &range, REG_STARTEND) == 0;
#else
    char copy[1024];
    if (length >= sizeof copy)
        return false;
    memcpy(copy, text, length);
    copy[length] = '\0';
    return regexec(regex, copy, 0, NULL, 0) == 0;
#endif
}

/* Does the text of NODE satisfy PREDICATE, before negation? */
static bool node_satisfies(const GenerixTsQuery *query, const GenerixTsTree *tree,
                           const TSQueryMatch *match, const Predicate *predicate, TSNode node)
{
    uint32_t start = ts_node_start_byte(node), end = ts_node_end_byte(node);
    if (start > end || end > tree->length)
        return false;
    const char *text = tree->text + start;
    uint32_t length = end - start;

    switch (predicate->op) {
    case PRED_MATCH:
        return regex_matches(&predicate->regex, text, length);
    case PRED_EQ:
        if (predicate->args[0].type == TSQueryPredicateStepTypeString) {
            uint32_t n = 0;
            const char *value =
                ts_query_string_value_for_id(query->query, predicate->args[0].value_id, &n);
            return value && n == length && memcmp(text, value, n) == 0;
        }
        /* Another capture: equal to its first node in this match. */
        for (uint16_t i = 0; i < match->capture_count; i++) {
            if (match->captures[i].index != predicate->args[0].value_id)
                continue;
            uint32_t s = ts_node_start_byte(match->captures[i].node);
            uint32_t e = ts_node_end_byte(match->captures[i].node);
            return s <= e && e <= tree->length && e - s == length &&
                   memcmp(text, tree->text + s, length) == 0;
        }
        return true; /* the other capture is absent from this match */
    case PRED_ANY_OF:
    case PRED_CONTAINS:
        for (uint32_t i = 0; i < predicate->arg_count; i++) {
            uint32_t n = 0;
            const char *value =
                ts_query_string_value_for_id(query->query, predicate->args[i].value_id, &n);
            if (!value)
                continue;
            if (predicate->op == PRED_ANY_OF ? (n == length && memcmp(text, value, n) == 0)
                                             : contains(text, length, value, n))
                return true;
        }
        return false;
    }
    return false;
}

static bool match_passes(const GenerixTsQuery *query, const GenerixTsTree *tree,
                         const TSQueryMatch *match)
{
    if (match->pattern_index >= query->pattern_count)
        return false;
    if (query->pattern_disabled[match->pattern_index])
        return false;
    for (uint32_t p = query->pattern_first[match->pattern_index];
         p < query->pattern_first[match->pattern_index + 1]; p++) {
        const Predicate *predicate = &query->predicates[p];
        uint32_t seen = 0, satisfied = 0;
        for (uint16_t i = 0; i < match->capture_count; i++) {
            if (match->captures[i].index != predicate->capture)
                continue;
            seen++;
            if (node_satisfies(query, tree, match, predicate, match->captures[i].node) !=
                predicate->negate)
                satisfied++;
        }
        /* A capture that is absent from the match constrains nothing. */
        if (seen && (predicate->any ? satisfied == 0 : satisfied != seen))
            return false;
    }
    return true;
}

/* --------------------------------------------------------------------------
 * Queries
 * -------------------------------------------------------------------------- */

void generix_ts_query_free(GenerixTsQuery *query)
{
    if (!query)
        return;
    for (uint32_t i = 0; i < query->predicate_count; i++)
        if (query->predicates[i].has_regex)
            regfree(&query->predicates[i].regex);
    free(query->predicates);
    free(query->pattern_first);
    free(query->pattern_disabled);
    free(query->capture_kinds);
    if (query->cursor)
        ts_query_cursor_delete(query->cursor);
    if (query->query)
        ts_query_delete(query->query);
    free(query);
}

static const char *query_error_name(TSQueryError error)
{
    switch (error) {
    case TSQueryErrorSyntax:    return "syntax error";
    case TSQueryErrorNodeType:  return "unknown node type";
    case TSQueryErrorField:     return "unknown field";
    case TSQueryErrorCapture:   return "unknown capture";
    case TSQueryErrorStructure: return "impossible pattern";
    case TSQueryErrorLanguage:  return "incompatible language";
    default:                    return "error";
    }
}

/* Compile LENGTH bytes of highlight query for LANGUAGE. The result can be run
 * any number of times, by one thread at a time. Returns NULL on a query the
 * grammar does not accept; generix_ts_last_error() says where. */
GenerixTsQuery *generix_ts_query_new(const TSLanguage *language, const char *source,
                                     uint32_t length)
{
    last_error[0] = '\0';
    if (!language || !source) {
        set_error("language and query source are required", NULL);
        return NULL;
    }
    GenerixTsQuery *query = calloc(1, sizeof *query);
    if (!query) {
        set_error("out of memory", NULL);
        return NULL;
    }
    uint32_t error_offset = 0;
    TSQueryError error_type = TSQueryErrorNone;
    query->language = language;
    query->query = ts_query_new(language, source, length, &error_offset, &error_type);
    if (!query->query) {
        char detail[64];
        snprintf(detail, sizeof detail, "%s at byte %u", query_error_name(error_type), error_offset);
        set_error("the query does not compile", detail);
        generix_ts_query_free(query);
        return NULL;
    }
    query->cursor = ts_query_cursor_new();
    query->capture_count = ts_query_capture_count(query->query);
    query->pattern_count = ts_query_pattern_count(query->query);

    uint32_t total = 0;
    for (uint32_t p = 0; p < query->pattern_count; p++) {
        uint32_t steps = 0;
        const TSQueryPredicateStep *step = ts_query_predicates_for_pattern(query->query, p, &steps);
        for (uint32_t i = 0; i < steps; i++)
            if (step[i].type == TSQueryPredicateStepTypeDone)
                total++;
    }
    query->capture_kinds = calloc(query->capture_count + 1u, sizeof *query->capture_kinds);
    query->pattern_first = calloc(query->pattern_count + 1u, sizeof *query->pattern_first);
    query->pattern_disabled = calloc(query->pattern_count + 1u, sizeof *query->pattern_disabled);
    query->predicates = calloc(total + 1u, sizeof *query->predicates);
    if (!query->cursor || !query->capture_kinds || !query->pattern_first ||
        !query->pattern_disabled || !query->predicates) {
        set_error("out of memory", NULL);
        generix_ts_query_free(query);
        return NULL;
    }

    for (uint32_t c = 0; c < query->capture_count; c++) {
        uint32_t n = 0;
        const char *name = ts_query_capture_name_for_id(query->query, c, &n);
        query->capture_kinds[c] = name ? kind_for_capture(name, n) : KIND_SKIP;
    }
    for (uint32_t p = 0; p < query->pattern_count; p++) {
        uint32_t steps = 0;
        const TSQueryPredicateStep *step = ts_query_predicates_for_pattern(query->query, p, &steps);
        query->pattern_first[p] = query->predicate_count;
        uint32_t first = 0;
        for (uint32_t i = 0; i < steps; i++) {
            if (step[i].type != TSQueryPredicateStepTypeDone)
                continue;
            int stored = build_predicate(query->query, step + first, i - first,
                                         &query->predicates[query->predicate_count]);
            if (stored > 0)
                query->predicate_count++;
            else if (stored < 0)
                query->pattern_disabled[p] = true;
            first = i + 1;
        }
    }
    query->pattern_first[query->pattern_count] = query->predicate_count;
    return query;
}

/* Run QUERY over TREE between START_BYTE and END_BYTE (END_BYTE 0 means the
 * end of the text) and write up to MAX_SPANS records to OUT_SPANS. Returns
 * the number of records the range holds, which is more than MAX_SPANS when
 * the buffer was too small, or -1 on an error. */
int32_t generix_ts_query_run(GenerixTsQuery *query, const GenerixTsTree *tree, uint32_t start_byte,
                             uint32_t end_byte, GenerixTsSpan *out_spans, uint32_t max_spans)
{
    last_error[0] = '\0';
    if (!query || !tree || (!out_spans && max_spans)) {
        set_error("query, tree and span buffer are required", NULL);
        return -1;
    }
    if (ts_tree_language(tree->tree) != query->language) {
        set_error("the query and the tree are for different grammars", NULL);
        return -1;
    }
    if (end_byte == 0 || end_byte > tree->length)
        end_byte = tree->length;
    if (start_byte >= end_byte)
        return 0;

    ts_query_cursor_set_byte_range(query->cursor, start_byte, end_byte);
    ts_query_cursor_exec(query->cursor, query->query, ts_tree_root_node(tree->tree));

    uint32_t total = 0;
    TSQueryMatch match;
    uint32_t capture_index = 0;
    while (ts_query_cursor_next_capture(query->cursor, &match, &capture_index)) {
        if (!match_passes(query, tree, &match)) {
            ts_query_cursor_remove_match(query->cursor, match.id);
            continue;
        }
        TSQueryCapture capture = match.captures[capture_index];
        uint32_t kind = capture.index < query->capture_count ? query->capture_kinds[capture.index]
                                                             : KIND_SKIP;
        if (kind == KIND_SKIP)
            continue;
        uint32_t start = ts_node_start_byte(capture.node);
        uint32_t end = ts_node_end_byte(capture.node);
        if (end <= start)
            continue;
        if (total < max_spans) {
            out_spans[total].start_byte = start;
            out_spans[total].end_byte = end;
            out_spans[total].kind_id = kind;
        }
        if (total < (uint32_t)INT32_MAX)
            total++;
    }
    return (int32_t)total;
}

/* Compile QUERY_SRC (a NUL-terminated highlights.scm) for LANG, run it over
 * the whole of TREE and release it again. Same result as generix_ts_query_run.
 * Callers that highlight repeatedly should keep a compiled query instead. */
int32_t generix_ts_query_highlights(const GenerixTsTree *tree, const TSLanguage *lang,
                                    const char *query_src, GenerixTsSpan *out_spans,
                                    uint32_t max_spans)
{
    if (!tree || !lang || !query_src) {
        set_error("tree, language and query source are required", NULL);
        return -1;
    }
    size_t length = strlen(query_src);
    if (length > UINT32_MAX) {
        set_error("the query is too long", NULL);
        return -1;
    }
    GenerixTsQuery *query = generix_ts_query_new(lang, query_src, (uint32_t)length);
    if (!query)
        return -1;
    int32_t count = generix_ts_query_run(query, tree, 0, 0, out_spans, max_spans);
    generix_ts_query_free(query);
    return count;
}

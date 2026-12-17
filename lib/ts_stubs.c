/* sa_ts_* interpreter helpers, batches A+B (all 34 externs: core
 * parse/node 22 + query 10 + incremental 2): dlopen libtree-sitter +
 * grammar .so files, mirroring sci
 * src/runtime/sa_tree_sitter.zig.  The ASM backend cannot dlopen
 * (static syscall-only) and keeps the honest probe surface; this stub
 * gives the interpreter the real ts_* path when the core library is
 * present, ERR_UNSUPPORTED (8) / available=0 when absent, exactly as
 * sci.
 *
 * Shape follows the keyring precedent (lib/keyring_stubs.c): argument
 * validation and out-slot clearing stay in OCaml, in sci's order; this
 * file owns dlopen/dlsym, the handle registries, and the raw calls.
 * Unlike keyring, tree-sitter is stateful and TSNode is a 32-byte
 * struct passed by value, so the registries live here (as in sci):
 * parsers / trees / nodes / queries / cursors are opaque u64 handles
 * from one shared counter starting at 1, never reused.  A tree owns a
 * copy of its source text (node_text reads from it); freeing a tree
 * drops every node handle registered against it.  Handles are
 * per-type: passing a tree handle where a node is expected is
 * ERR_HANDLE (2), as in sci.
 *
 * Batch B ownership (sci imposes no cross-checks beyond the
 * registries, and neither do we): a query is independent of any
 * parser/tree; a cursor bound by query_exec borrows the query and
 * the exec node's tree, and its current match borrows capture nodes
 * from that tree.  The caller must keep the query and tree alive
 * while the cursor is in use and free capture node handles before
 * their tree (tree_free drops them anyway).  Freeing a query/tree
 * out from under a live cursor is a use-after-free in sci and here;
 * see the draft README for the optional hardening discussion.
 * tree_edit mutates the raw old tree in place and does not update
 * its source copy; parse_incremental does not consume the old tree
 * (free it separately) and the new tree owns a copy of the new
 * source.
 *
 * Library resolution (sci, plus two documented deviations):
 *   core:    $SA_TREE_SITTER_DIR/libtree-sitter.so if the env var is
 *            set and non-empty and loads, else the loader path.
 *   grammar: $core_dir/libtree-sitter-<name>.so when the core came
 *            from a directory, else the loader path; the language
 *            object comes from symbol tree_sitter_<name>.
 *   Deviation 1 (loader-path candidates): sci tries only
 *            "libtree-sitter.so" (the -dev symlink).  Distro runtime
 *            packages ship only the soname, so after the sci name we
 *            also try "libtree-sitter.so.0".  On a machine with only
 *            the soname, sci reports available=0 and we report 1.
 *            Delete the second candidate for strict sci parity.
 *   Deviation 2 (reload on env change): sci reads the env once and
 *            caches missing/ready forever.  Following keyring, we
 *            re-check SA_TREE_SITTER_DIR on every ensure_ts() and
 *            reload when it changes -- but only while no parser/tree/
 *            node/query/cursor handle is live, because live entries hold raw
 *            pointers into the old library.  With live handles the
 *            old library (and its availability) is kept.  This exists
 *            so tests can inject a fake core/grammar fixture through
 *            SA_TREE_SITTER_DIR in a process that already probed
 *            sa_ts_available.  Grammar cache is dropped on reload.
 *   Batch B closed batch A's deviation 3: all 33 core symbols sci
 *   requires (including the 10 query/tree_edit symbols) must resolve
 *   before available=1, all-or-nothing.  ts_language_version still
 *   falls back to its newer name ts_language_abi_version (a core
 *   with only the new name reports available=1 here, 0 in sci).
 *
 * Status codes match sci: OK 0, ERR_INVALID 1, ERR_HANDLE 2,
 * ERR_NOT_FOUND 3, ERR_NOMEM 5, ERR_IO 6, ERR_UNSUPPORTED 8,
 * ERR_TRUNCATED 9 (truncation itself is decided in OCaml copyOut).
 * Grammar ABI outside 13..15 -> ERR_UNSUPPORTED; missing grammar ->
 * ERR_NOT_FOUND; parse with no language set (core returns NULL) ->
 * ERR_INVALID.
 *
 * Threading: called only from the OCaml interpreter thread; no locks,
 * and the OCaml runtime lock is not released around ts_* calls (same
 * as keyring_stubs.c).  A long parse therefore blocks other OCaml
 * threads.  Revisit only if interp grows real concurrency.
 */

#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

enum {
  TS_OK = 0,
  TS_ERR_INVALID = 1,
  TS_ERR_HANDLE = 2,
  TS_ERR_NOT_FOUND = 3,
  TS_ERR_NOMEM = 5,
  TS_ERR_IO = 6,
  TS_ERR_UNSUPPORTED = 8
};

#define TS_ABI_MIN 13
#define TS_ABI_MAX 15

/* tree-sitter C ABI shapes (api.h).  TSNode is passed/returned by
 * value; layout must match the loaded core exactly. */
typedef struct {
  uint32_t context[4];
  const void *id;
  const void *tree;
} TSNode;

typedef struct {
  uint32_t row;
  uint32_t column; /* bytes */
} TSPoint;

/* Batch B ABI shapes (api.h): a match's captures array is owned by
 * the core/cursor and only borrowed until the next next_match /
 * exec / cursor_delete, exactly as in sci, which copies the
 * TSQueryMatch struct (not the captures) into its cursor entry. */
typedef struct {
  TSNode node;
  uint32_t index; /* capture name id */
} TSQueryCapture;

typedef struct {
  uint32_t id;
  uint16_t pattern_index;
  uint16_t capture_count;
  const TSQueryCapture *captures;
} TSQueryMatch;

typedef struct {
  uint32_t start_byte;
  uint32_t old_end_byte;
  uint32_t new_end_byte;
  TSPoint start_point;
  TSPoint old_end_point;
  TSPoint new_end_point;
} TSInputEdit;

_Static_assert(sizeof(TSNode) == 32, "TSNode layout");
_Static_assert(sizeof(TSQueryCapture) == 40, "TSQueryCapture layout");
_Static_assert(sizeof(TSQueryMatch) == 16, "TSQueryMatch layout");
_Static_assert(sizeof(TSInputEdit) == 36, "TSInputEdit layout");

typedef void *(*FnParserNew)(void);
typedef void (*FnParserDelete)(void *);
typedef int (*FnParserSetLanguage)(void *, const void *);
typedef uint32_t (*FnLanguageVersion)(const void *);
typedef void *(*FnParseString)(void *, const void *, const char *, uint32_t);
typedef void (*FnTreeDelete)(void *);
typedef TSNode (*FnTreeRootNode)(const void *);
typedef char *(*FnNodeString)(TSNode);
typedef const char *(*FnNodeType)(TSNode);
typedef int (*FnNodeIsNull)(TSNode);
typedef uint32_t (*FnNodeChildCount)(TSNode);
typedef TSNode (*FnNodeChild)(TSNode, uint32_t);
typedef TSNode (*FnNodeChildByFieldName)(TSNode, const char *, uint32_t);
typedef uint32_t (*FnNodeByte)(TSNode);
typedef TSNode (*FnNodeParent)(TSNode);
typedef int (*FnNodeFlag)(TSNode);
typedef TSPoint (*FnNodePoint)(TSNode);
typedef const void *(*FnLanguageFn)(void);
typedef void *(*FnQueryNew)(const void *, const char *, uint32_t,
                            uint32_t *, uint32_t *);
typedef void (*FnQueryDelete)(void *);
typedef uint32_t (*FnQueryCount)(const void *);
typedef const char *(*FnQueryCaptureName)(const void *, uint32_t,
                                          uint32_t *);
typedef void *(*FnQueryCursorNew)(void);
typedef void (*FnQueryCursorDelete)(void *);
typedef void (*FnQueryCursorExec)(void *, const void *, TSNode);
typedef int (*FnQueryCursorNextMatch)(void *, TSQueryMatch *);
typedef void (*FnTreeEdit)(void *, const TSInputEdit *);

static struct {
  FnParserNew parser_new;
  FnParserDelete parser_delete;
  FnParserSetLanguage parser_set_language;
  FnLanguageVersion language_version;
  FnParseString parse_string;
  FnTreeDelete tree_delete;
  FnTreeRootNode tree_root_node;
  FnNodeString node_string;
  FnNodeType node_type;
  FnNodeIsNull node_is_null;
  FnNodeChildCount node_child_count;
  FnNodeChildCount node_named_child_count;
  FnNodeChild node_child;
  FnNodeChild node_named_child;
  FnNodeChildByFieldName node_child_by_field_name;
  FnNodeByte node_start_byte;
  FnNodeByte node_end_byte;
  FnNodeParent node_parent;
  FnNodeFlag node_is_named;
  FnNodeFlag node_is_missing;
  FnNodeFlag node_has_error;
  FnNodePoint node_start_point;
  FnNodePoint node_end_point;
  FnQueryNew query_new;
  FnQueryDelete query_delete;
  FnQueryCount query_pattern_count;
  FnQueryCount query_capture_count;
  FnQueryCaptureName query_capture_name_for_id;
  FnQueryCursorNew query_cursor_new;
  FnQueryCursorDelete query_cursor_delete;
  FnQueryCursorExec query_cursor_exec;
  FnQueryCursorNextMatch query_cursor_next_match;
  FnTreeEdit tree_edit;
} fns;

static void *core_handle = NULL;
static char *core_dir = NULL; /* owned; set when core came from a dir */
static char *loaded_env = NULL; /* owned; SA_TREE_SITTER_DIR at load */
static int core_ready = 0;
static int core_tried = 0;

/* Grammar cache: name -> language object.  Grammar libraries are
 * never dlclose'd while cached (language objects point into them);
 * the cache is dropped only on core reload, when no handles are
 * live.  sci keys this by Wyhash(name); we key by the string itself
 * to avoid hash-collision aliasing two grammars. */
struct grammar_entry {
  char *name;
  void *lib;
  const void *lang;
  struct grammar_entry *next;
};
static struct grammar_entry *grammars = NULL;

/* ---------------- registries ----------------
 * Singly-linked lists; sci uses hash maps.  Handle counts in an
 * interpreter session are small and lookup is not hot next to a
 * parse, but swap in a hash table if profiling ever says otherwise.
 * One shared counter across all five types, starting at 1, never
 * reused -- forged or stale handles miss the list -> ERR_HANDLE. */

struct parser_entry {
  uint64_t handle;
  void *raw;
  struct parser_entry *next;
};
struct tree_entry {
  uint64_t handle;
  void *raw;
  char *source; /* owned copy, source_len bytes, not NUL-terminated
                   semantics: node_text slices by byte range */
  size_t source_len;
  struct tree_entry *next;
};
struct node_entry {
  uint64_t handle;
  TSNode node;
  uint64_t tree_handle;
  struct node_entry *next;
};
struct query_entry {
  uint64_t handle;
  void *raw;
  struct query_entry *next;
};
struct cursor_entry {
  uint64_t handle;
  void *raw;
  uint64_t tree_handle; /* tree of the exec node; 0 before exec */
  int has_match;
  TSQueryMatch match; /* captures borrowed from the core cursor */
  struct cursor_entry *next;
};

static struct parser_entry *parsers = NULL;
static struct tree_entry *trees = NULL;
static struct node_entry *nodes = NULL;
static struct query_entry *queries = NULL;
static struct cursor_entry *cursors = NULL;
static uint64_t next_handle = 1;

static int any_live_handles(void)
{
  return parsers != NULL || trees != NULL || nodes != NULL ||
         queries != NULL || cursors != NULL;
}

static struct parser_entry *find_parser(uint64_t h)
{
  struct parser_entry *e;
  for (e = parsers; e; e = e->next)
    if (e->handle == h) return e;
  return NULL;
}

static struct tree_entry *find_tree(uint64_t h)
{
  struct tree_entry *e;
  for (e = trees; e; e = e->next)
    if (e->handle == h) return e;
  return NULL;
}

static struct node_entry *find_node(uint64_t h)
{
  struct node_entry *e;
  for (e = nodes; e; e = e->next)
    if (e->handle == h) return e;
  return NULL;
}

static struct query_entry *find_query(uint64_t h)
{
  struct query_entry *e;
  for (e = queries; e; e = e->next)
    if (e->handle == h) return e;
  return NULL;
}

static struct cursor_entry *find_cursor(uint64_t h)
{
  struct cursor_entry *e;
  for (e = cursors; e; e = e->next)
    if (e->handle == h) return e;
  return NULL;
}

/* Returns 0 on allocation failure. */
static uint64_t register_node(TSNode node, uint64_t tree_handle)
{
  struct node_entry *e = malloc(sizeof(*e));
  if (!e) return 0;
  e->handle = next_handle++;
  e->node = node;
  e->tree_handle = tree_handle;
  e->next = nodes;
  nodes = e;
  return e->handle;
}

/* ---------------- loading ---------------- */

static void drop_grammars(void)
{
  while (grammars) {
    struct grammar_entry *e = grammars;
    grammars = e->next;
    if (e->lib) dlclose(e->lib);
    free(e->name);
    free(e);
  }
}

static void unload_core(void)
{
  drop_grammars();
  if (core_handle) dlclose(core_handle);
  core_handle = NULL;
  core_ready = 0;
  free(core_dir);
  core_dir = NULL;
  memset(&fns, 0, sizeof(fns));
}

#define SYM(field, name)                                                  \
  do {                                                                    \
    fns.field = (__typeof__(fns.field))dlsym(handle, name);               \
    if (!fns.field) goto missing_symbol;                                  \
  } while (0)

static int ensure_ts(void)
{
  const char *env = getenv("SA_TREE_SITTER_DIR");
  const char *env_key = env ? env : "";
  void *handle = NULL;
  char *dir_used = NULL;

  if (core_tried && loaded_env && strcmp(loaded_env, env_key) == 0)
    return core_ready;
  if (core_tried && any_live_handles())
    return core_ready; /* keep old library; see deviation 2 */
  if (core_tried)
    unload_core();
  core_tried = 1;
  free(loaded_env);
  loaded_env = strdup(env_key);
  if (!loaded_env) return 0;

  if (env && *env) {
    size_t len = strlen(env) + strlen("/libtree-sitter.so") + 1;
    char *path = malloc(len);
    if (path) {
      snprintf(path, len, "%s/libtree-sitter.so", env);
      handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
      free(path);
      if (handle) dir_used = strdup(env);
    }
  }
  /* An explicit SA_TREE_SITTER_DIR is authoritative: if it does not
     provide the core library, report unavailable instead of silently
     falling back to a system copy (tests use this to exercise the
     missing-library path on machines where the distro package is
     installed). */
  if (!handle && !(env && *env))
    handle = dlopen("libtree-sitter.so", RTLD_NOW | RTLD_LOCAL);
  if (!handle && !(env && *env)) /* deviation 1: distro soname */
    handle = dlopen("libtree-sitter.so.0", RTLD_NOW | RTLD_LOCAL);
  if (!handle) {
    free(dir_used);
    return 0;
  }

  SYM(parser_new, "ts_parser_new");
  SYM(parser_delete, "ts_parser_delete");
  SYM(parser_set_language, "ts_parser_set_language");
  fns.language_version =
      (FnLanguageVersion)dlsym(handle, "ts_language_version");
  if (!fns.language_version)
    fns.language_version =
        (FnLanguageVersion)dlsym(handle, "ts_language_abi_version");
  if (!fns.language_version) goto missing_symbol;
  SYM(parse_string, "ts_parser_parse_string");
  SYM(tree_delete, "ts_tree_delete");
  SYM(tree_root_node, "ts_tree_root_node");
  SYM(node_string, "ts_node_string");
  SYM(node_type, "ts_node_type");
  SYM(node_is_null, "ts_node_is_null");
  SYM(node_child_count, "ts_node_child_count");
  SYM(node_named_child_count, "ts_node_named_child_count");
  SYM(node_child, "ts_node_child");
  SYM(node_named_child, "ts_node_named_child");
  SYM(node_child_by_field_name, "ts_node_child_by_field_name");
  SYM(node_start_byte, "ts_node_start_byte");
  SYM(node_end_byte, "ts_node_end_byte");
  SYM(node_parent, "ts_node_parent");
  SYM(node_is_named, "ts_node_is_named");
  SYM(node_is_missing, "ts_node_is_missing");
  SYM(node_has_error, "ts_node_has_error");
  SYM(node_start_point, "ts_node_start_point");
  SYM(node_end_point, "ts_node_end_point");
  SYM(query_new, "ts_query_new");
  SYM(query_delete, "ts_query_delete");
  SYM(query_pattern_count, "ts_query_pattern_count");
  SYM(query_capture_count, "ts_query_capture_count");
  SYM(query_capture_name_for_id, "ts_query_capture_name_for_id");
  SYM(query_cursor_new, "ts_query_cursor_new");
  SYM(query_cursor_delete, "ts_query_cursor_delete");
  SYM(query_cursor_exec, "ts_query_cursor_exec");
  SYM(query_cursor_next_match, "ts_query_cursor_next_match");
  SYM(tree_edit, "ts_tree_edit");

  core_handle = handle;
  core_dir = dir_used;
  core_ready = 1;
  return 1;

missing_symbol:
  /* All-or-nothing, as in sci: a partial core is no core. */
  dlclose(handle);
  free(dir_used);
  memset(&fns, 0, sizeof(fns));
  return 0;
}

/* Caller has validated name: 1..64 chars of [a-z0-9_].  Returns the
 * language object or NULL (missing grammar / symbol / NULL language;
 * all map to ERR_NOT_FOUND in sci).  Allocation failure also returns
 * NULL: sci propagates it as NOT_FOUND from loadLanguageLocked's
 * error union in set_language/query_new, so this matches. */
static const void *load_language(const char *name)
{
  struct grammar_entry *e;
  void *lib = NULL;
  char *path, *sym;
  size_t len;
  FnLanguageFn lang_fn;
  const void *lang;

  for (e = grammars; e; e = e->next)
    if (strcmp(e->name, name) == 0) return e->lang;

  if (core_dir) {
    len = strlen(core_dir) + strlen("/libtree-sitter-.so") +
          strlen(name) + 1;
    path = malloc(len);
    if (!path) return NULL;
    snprintf(path, len, "%s/libtree-sitter-%s.so", core_dir, name);
    lib = dlopen(path, RTLD_NOW | RTLD_LOCAL);
    free(path);
  }
  if (!lib) {
    len = strlen("libtree-sitter-.so") + strlen(name) + 1;
    path = malloc(len);
    if (!path) return NULL;
    snprintf(path, len, "libtree-sitter-%s.so", name);
    lib = dlopen(path, RTLD_NOW | RTLD_LOCAL);
    free(path);
    if (!lib) return NULL;
  }
  len = strlen("tree_sitter_") + strlen(name) + 1;
  sym = malloc(len);
  if (!sym) {
    dlclose(lib);
    return NULL;
  }
  snprintf(sym, len, "tree_sitter_%s", name);
  lang_fn = (FnLanguageFn)dlsym(lib, sym);
  free(sym);
  if (!lang_fn) {
    dlclose(lib);
    return NULL;
  }
  lang = lang_fn();
  if (!lang) {
    dlclose(lib);
    return NULL;
  }
  e = malloc(sizeof(*e));
  if (!e) {
    dlclose(lib);
    return NULL;
  }
  e->name = strdup(name);
  if (!e->name) {
    free(e);
    dlclose(lib);
    return NULL;
  }
  e->lib = lib;
  e->lang = lang;
  e->next = grammars;
  grammars = e;
  return lang;
}

/* ---------------- OCaml-facing helpers ----------------
 * Every entry point returns the sci status as (part of) its result;
 * OCaml owns out-slot clearing and copyOut truncation.  String
 * results are "" on error.  Handle results are 0 on error, and also
 * 0 with status OK for "absent child/parent" (sci semantics). */

static value pair_status_handle(int status, uint64_t handle)
{
  CAMLparam0();
  CAMLlocal1(pair);
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(status));
  Store_field(pair, 1, caml_copy_int64((int64_t)handle));
  CAMLreturn(pair);
}

static value pair_status_string(int status, const char *text, size_t len)
{
  CAMLparam0();
  CAMLlocal2(pair, s);
  s = caml_alloc_string(len);
  if (len) memcpy((char *)String_val(s), text, len);
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(status));
  Store_field(pair, 1, s);
  CAMLreturn(pair);
}

static value triple_status_int_int(int status, uint32_t a, uint32_t b)
{
  CAMLparam0();
  CAMLlocal1(t);
  t = caml_alloc_tuple(3);
  Store_field(t, 0, Val_int(status));
  Store_field(t, 1, Val_int((int)a));
  Store_field(t, 2, Val_int((int)b));
  CAMLreturn(t);
}

/* u32 results ride in OCaml ints as their signed reinterpretation
 * (same as batch A's counts/byte ranges): interp stores them back
 * with a U32 mem_store, restoring the exact bits. */
static value quad_status_handle_u32_u32(int status, uint64_t handle,
                                        uint32_t a, uint32_t b)
{
  CAMLparam0();
  CAMLlocal1(t);
  t = caml_alloc_tuple(4);
  Store_field(t, 0, Val_int(status));
  Store_field(t, 1, caml_copy_int64((int64_t)handle));
  Store_field(t, 2, Val_int((int)a));
  Store_field(t, 3, Val_int((int)b));
  CAMLreturn(t);
}

static value quad_status_u32_u32_u32(int status, uint32_t a, uint32_t b,
                                     uint32_t d)
{
  CAMLparam0();
  CAMLlocal1(t);
  t = caml_alloc_tuple(4);
  Store_field(t, 0, Val_int(status));
  Store_field(t, 1, Val_int((int)a));
  Store_field(t, 2, Val_int((int)b));
  Store_field(t, 3, Val_int((int)d));
  CAMLreturn(t);
}

static value triple_status_handle_u32(int status, uint64_t handle,
                                      uint32_t a)
{
  CAMLparam0();
  CAMLlocal1(t);
  t = caml_alloc_tuple(3);
  Store_field(t, 0, Val_int(status));
  Store_field(t, 1, caml_copy_int64((int64_t)handle));
  Store_field(t, 2, Val_int((int)a));
  CAMLreturn(t);
}

static value pair_status_u32(int status, uint32_t a)
{
  CAMLparam0();
  CAMLlocal1(pair);
  pair = caml_alloc_tuple(2);
  Store_field(pair, 0, Val_int(status));
  Store_field(pair, 1, Val_int((int)a));
  CAMLreturn(pair);
}

/* ---------------- batch A entry points (22) ---------------- */

CAMLprim value sa_ts_available_c(value unit)
{
  (void)unit;
  return Val_int(ensure_ts() ? 1 : 0);
}

/* -> (status, handle).  Out-slot null check + clearing in OCaml. */
CAMLprim value sa_ts_parser_new_c(value unit)
{
  void *raw;
  struct parser_entry *e;
  (void)unit;
  if (!ensure_ts())
    return pair_status_handle(TS_ERR_UNSUPPORTED, 0);
  raw = fns.parser_new();
  if (!raw)
    return pair_status_handle(TS_ERR_IO, 0);
  e = malloc(sizeof(*e));
  if (!e) {
    fns.parser_delete(raw);
    return pair_status_handle(TS_ERR_NOMEM, 0);
  }
  e->handle = next_handle++;
  e->raw = raw;
  e->next = parsers;
  parsers = e;
  return pair_status_handle(TS_OK, e->handle);
}

/* No ensure_ts: sci frees consult only the registry, so freeing an
 * unknown handle is ERR_HANDLE even with no library loaded.  Same
 * for tree_free / node_free and every node_* reader below: handles
 * can only exist if the core loaded, and stale handles must report
 * ERR_HANDLE, never ERR_UNSUPPORTED. */
CAMLprim value sa_ts_parser_free_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct parser_entry **pp = &parsers;
  while (*pp && (*pp)->handle != h) pp = &(*pp)->next;
  if (!*pp) return Val_int(TS_ERR_HANDLE);
  {
    struct parser_entry *e = *pp;
    *pp = e->next;
    fns.parser_delete(e->raw);
    free(e);
  }
  return Val_int(TS_OK);
}

/* Name charset/length validated in OCaml first (ERR_INVALID precedes
 * ERR_UNSUPPORTED in sci).  Order here: unsupported -> handle ->
 * grammar not found -> ABI unsupported -> set_language refused. */
CAMLprim value sa_ts_parser_set_language_c(value handle, value name)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct parser_entry *e;
  const void *lang;
  uint32_t version;
  if (!ensure_ts()) return Val_int(TS_ERR_UNSUPPORTED);
  e = find_parser(h);
  if (!e) return Val_int(TS_ERR_HANDLE);
  lang = load_language(String_val(name));
  if (!lang) return Val_int(TS_ERR_NOT_FOUND);
  version = fns.language_version(lang);
  if (version < TS_ABI_MIN || version > TS_ABI_MAX)
    return Val_int(TS_ERR_UNSUPPORTED);
  if (!fns.parser_set_language(e->raw, lang))
    return Val_int(TS_ERR_UNSUPPORTED);
  return Val_int(TS_OK);
}

/* Source length <= UINT32_MAX and out-slot handling in OCaml.
 * Order (sci parseImpl): unsupported -> parser handle -> old-tree
 * handle (incremental only) -> parse.  NULL tree (no language set,
 * timeout, cancellation) is ERR_INVALID, as in sci.  The new tree
 * entry owns a copy of the (new) source for node_text; the old tree
 * is borrowed, not consumed -- the caller frees it separately. */
static value parse_common(value handle, uint64_t old_handle, int has_old,
                          value src)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct parser_entry *p;
  struct tree_entry *old = NULL;
  void *raw;
  struct tree_entry *e;
  size_t len = caml_string_length(src);
  if (!ensure_ts())
    return pair_status_handle(TS_ERR_UNSUPPORTED, 0);
  p = find_parser(h);
  if (!p)
    return pair_status_handle(TS_ERR_HANDLE, 0);
  if (has_old) {
    old = find_tree(old_handle);
    if (!old)
      return pair_status_handle(TS_ERR_HANDLE, 0);
  }
  raw = fns.parse_string(p->raw, old ? old->raw : NULL, String_val(src),
                         (uint32_t)len);
  if (!raw)
    return pair_status_handle(TS_ERR_INVALID, 0);
  e = malloc(sizeof(*e));
  if (!e) {
    fns.tree_delete(raw);
    return pair_status_handle(TS_ERR_NOMEM, 0);
  }
  e->source = malloc(len ? len : 1);
  if (!e->source) {
    free(e);
    fns.tree_delete(raw);
    return pair_status_handle(TS_ERR_NOMEM, 0);
  }
  memcpy(e->source, String_val(src), len);
  e->source_len = len;
  e->handle = next_handle++;
  e->raw = raw;
  e->next = trees;
  trees = e;
  return pair_status_handle(TS_OK, e->handle);
}

CAMLprim value sa_ts_parse_c(value handle, value src)
{
  return parse_common(handle, 0, 0, src);
}

/* old_tree == 0 is ERR_INVALID in sci, but that check precedes even
 * out-slot clearing there, so it lives in interp (see wiring doc);
 * by the time we are called old_handle is non-zero.  With no core
 * loaded this is ERR_UNSUPPORTED before any handle check, as in
 * sci's parseImpl. */
CAMLprim value sa_ts_parse_incremental_c(value handle, value old_tree,
                                        value src)
{
  return parse_common(handle, (uint64_t)Int64_val(old_tree), 1, src);
}

/* Freeing a tree invalidates (drops) all its node handles first,
 * then deletes the raw tree and the source copy.  Parser and tree
 * lifetimes are independent: a parser may be freed while its trees
 * live, and vice versa (sci imposes no ordering). */
CAMLprim value sa_ts_tree_free_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct tree_entry **tp = &trees;
  struct node_entry **np = &nodes;
  struct tree_entry *e;
  while (*tp && (*tp)->handle != h) tp = &(*tp)->next;
  if (!*tp) return Val_int(TS_ERR_HANDLE);
  e = *tp;
  *tp = e->next;
  while (*np) {
    if ((*np)->tree_handle == h) {
      struct node_entry *dead = *np;
      *np = dead->next;
      free(dead);
    } else {
      np = &(*np)->next;
    }
  }
  fns.tree_delete(e->raw);
  free(e->source);
  free(e);
  return Val_int(TS_OK);
}

CAMLprim value sa_ts_tree_root_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct tree_entry *e = find_tree(h);
  uint64_t nh;
  if (!e) return pair_status_handle(TS_ERR_HANDLE, 0);
  nh = register_node(fns.tree_root_node(e->raw), h);
  if (!nh) return pair_status_handle(TS_ERR_NOMEM, 0);
  return pair_status_handle(TS_OK, nh);
}

/* -> (status, sexp).  Handle checked before any buffer validation
 * (OCaml copyOut runs only on status OK); ts_node_string result is
 * malloc'd by the core and freed with libc free, as in sci. */
CAMLprim value sa_ts_tree_sexp_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct tree_entry *e = find_tree(h);
  char *text;
  value result;
  if (!e) return pair_status_string(TS_ERR_HANDLE, "", 0);
  text = fns.node_string(fns.tree_root_node(e->raw));
  if (!text) return pair_status_string(TS_ERR_IO, "", 0);
  result = pair_status_string(TS_OK, text, strlen(text));
  free(text);
  return result;
}

CAMLprim value sa_ts_node_free_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry **np = &nodes;
  while (*np && (*np)->handle != h) np = &(*np)->next;
  if (!*np) return Val_int(TS_ERR_HANDLE);
  {
    struct node_entry *e = *np;
    *np = e->next;
    free(e);
  }
  return Val_int(TS_OK);
}

CAMLprim value sa_ts_node_type_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  const char *text;
  if (!e) return pair_status_string(TS_ERR_HANDLE, "", 0);
  text = fns.node_type(e->node);
  if (!text) return pair_status_string(TS_ERR_IO, "", 0);
  return pair_status_string(TS_OK, text, strlen(text));
}

CAMLprim value sa_ts_node_text_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  struct tree_entry *t;
  uint32_t start, end;
  if (!e) return pair_status_string(TS_ERR_HANDLE, "", 0);
  t = find_tree(e->tree_handle);
  if (!t) return pair_status_string(TS_ERR_HANDLE, "", 0);
  start = fns.node_start_byte(e->node);
  end = fns.node_end_byte(e->node);
  if (end > t->source_len || start > end)
    return pair_status_string(TS_ERR_IO, "", 0);
  return pair_status_string(TS_OK, t->source + start, end - start);
}

CAMLprim value sa_ts_node_byte_range_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  if (!e) return triple_status_int_int(TS_ERR_HANDLE, 0, 0);
  return triple_status_int_int(TS_OK, fns.node_start_byte(e->node),
                               fns.node_end_byte(e->node));
}

static value node_count(value handle, FnNodeChildCount fn)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  CAMLparam0();
  CAMLlocal1(pair);
  pair = caml_alloc_tuple(2);
  if (!e) {
    Store_field(pair, 0, Val_int(TS_ERR_HANDLE));
    Store_field(pair, 1, Val_int(0));
  } else {
    Store_field(pair, 0, Val_int(TS_OK));
    Store_field(pair, 1, Val_int((int)fn(e->node)));
  }
  CAMLreturn(pair);
}

CAMLprim value sa_ts_node_child_count_c(value handle)
{
  return node_count(handle, fns.node_child_count);
}

CAMLprim value sa_ts_node_named_child_count_c(value handle)
{
  return node_count(handle, fns.node_named_child_count);
}

/* Absent child is (OK, 0), not an error.  Index is u32 in sci; the
 * OCaml side passes the low 32 bits of the SA argument. */
CAMLprim value sa_ts_node_child_c(value handle, value index, value named)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  TSNode child;
  uint64_t nh;
  if (!e) return pair_status_handle(TS_ERR_HANDLE, 0);
  child = (Int_val(named) != 0 ? fns.node_named_child : fns.node_child)(
      e->node, (uint32_t)Int_val(index));
  if (fns.node_is_null(child))
    return pair_status_handle(TS_OK, 0);
  nh = register_node(child, e->tree_handle);
  if (!nh) return pair_status_handle(TS_ERR_NOMEM, 0);
  return pair_status_handle(TS_OK, nh);
}

/* Field name length 1..64 validated in OCaml (after out-slot
 * clearing, before handle lookup -- sci order).  Absent field is
 * (OK, 0). */
CAMLprim value sa_ts_node_child_by_field_c(value handle, value field)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  TSNode child;
  uint64_t nh;
  if (!e) return pair_status_handle(TS_ERR_HANDLE, 0);
  child = fns.node_child_by_field_name(
      e->node, String_val(field), (uint32_t)caml_string_length(field));
  if (fns.node_is_null(child))
    return pair_status_handle(TS_OK, 0);
  nh = register_node(child, e->tree_handle);
  if (!nh) return pair_status_handle(TS_ERR_NOMEM, 0);
  return pair_status_handle(TS_OK, nh);
}

/* Root's parent is (OK, 0). */
CAMLprim value sa_ts_node_parent_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  TSNode parent;
  uint64_t nh;
  if (!e) return pair_status_handle(TS_ERR_HANDLE, 0);
  parent = fns.node_parent(e->node);
  if (fns.node_is_null(parent))
    return pair_status_handle(TS_OK, 0);
  nh = register_node(parent, e->tree_handle);
  if (!nh) return pair_status_handle(TS_ERR_NOMEM, 0);
  return pair_status_handle(TS_OK, nh);
}

static value node_flag(value handle, FnNodeFlag fn)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  CAMLparam0();
  CAMLlocal1(pair);
  pair = caml_alloc_tuple(2);
  if (!e) {
    Store_field(pair, 0, Val_int(TS_ERR_HANDLE));
    Store_field(pair, 1, Val_int(0));
  } else {
    Store_field(pair, 0, Val_int(TS_OK));
    Store_field(pair, 1, Val_int(fn(e->node) ? 1 : 0));
  }
  CAMLreturn(pair);
}

CAMLprim value sa_ts_node_is_named_c(value handle)
{
  return node_flag(handle, fns.node_is_named);
}

CAMLprim value sa_ts_node_is_missing_c(value handle)
{
  return node_flag(handle, fns.node_is_missing);
}

CAMLprim value sa_ts_node_has_error_c(value handle)
{
  return node_flag(handle, fns.node_has_error);
}

static value node_point(value handle, FnNodePoint fn)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct node_entry *e = find_node(h);
  TSPoint pt;
  if (!e) return triple_status_int_int(TS_ERR_HANDLE, 0, 0);
  pt = fn(e->node);
  return triple_status_int_int(TS_OK, pt.row, pt.column);
}

CAMLprim value sa_ts_node_start_point_c(value handle)
{
  return node_point(handle, fns.node_start_point);
}

CAMLprim value sa_ts_node_end_point_c(value handle)
{
  return node_point(handle, fns.node_end_point);
}

/* ---------------- batch B entry points (12) ----------------
 * Registry-only functions (query_free, counts, capture_name,
 * cursor_free, exec, next_match, match_capture, tree_edit) do not
 * call ensure_ts, mirroring batch A: handles can only exist if the
 * core loaded, and unknown handles are ERR_HANDLE even with no core
 * (the interp probe surface already returns 2 for these).  Only the
 * constructors (query_new, cursor_new) and parse_incremental probe
 * the library and can return ERR_UNSUPPORTED. */

/* -> (status, handle, err_offset, err_kind).  Language name
 * charset/length and source length validated in OCaml first
 * (ERR_INVALID precedes ERR_UNSUPPORTED in sci); out-slot clearing
 * (out_query U64, err slots U32 when non-null) also in OCaml.
 * Order here: unsupported -> grammar not found -> ABI unsupported
 * -> compile.  Compile failure is ERR_INVALID with the core's
 * TSQueryError offset/kind (1 syntax, 2 node type, 3 field,
 * 4 capture, 5 structure, 6 language); every other path reports
 * offset/kind 0, matching sci's cleared-then-maybe-rewritten slots.
 * The grammar cache is shared with parser_set_language, and the ABI
 * gate is re-checked exactly as in sci. */
CAMLprim value sa_ts_query_new_c(value lang_name, value src)
{
  const void *lang;
  uint32_t version, err_offset = 0, err_kind = 0;
  void *raw;
  struct query_entry *e;
  if (!ensure_ts())
    return quad_status_handle_u32_u32(TS_ERR_UNSUPPORTED, 0, 0, 0);
  lang = load_language(String_val(lang_name));
  if (!lang)
    return quad_status_handle_u32_u32(TS_ERR_NOT_FOUND, 0, 0, 0);
  version = fns.language_version(lang);
  if (version < TS_ABI_MIN || version > TS_ABI_MAX)
    return quad_status_handle_u32_u32(TS_ERR_UNSUPPORTED, 0, 0, 0);
  raw = fns.query_new(lang, String_val(src),
                      (uint32_t)caml_string_length(src), &err_offset,
                      &err_kind);
  if (!raw)
    return quad_status_handle_u32_u32(TS_ERR_INVALID, 0, err_offset,
                                      err_kind);
  e = malloc(sizeof(*e));
  if (!e) {
    fns.query_delete(raw);
    return quad_status_handle_u32_u32(TS_ERR_NOMEM, 0, 0, 0);
  }
  e->handle = next_handle++;
  e->raw = raw;
  e->next = queries;
  queries = e;
  return quad_status_handle_u32_u32(TS_OK, e->handle, 0, 0);
}

CAMLprim value sa_ts_query_free_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct query_entry **qp = &queries;
  while (*qp && (*qp)->handle != h) qp = &(*qp)->next;
  if (!*qp) return Val_int(TS_ERR_HANDLE);
  {
    struct query_entry *e = *qp;
    *qp = e->next;
    fns.query_delete(e->raw);
    free(e);
  }
  return Val_int(TS_OK);
}

static value query_count(value handle, FnQueryCount fn)
{
  struct query_entry *e = find_query((uint64_t)Int64_val(handle));
  if (!e) return pair_status_u32(TS_ERR_HANDLE, 0);
  return pair_status_u32(TS_OK, fn(e->raw));
}

CAMLprim value sa_ts_query_pattern_count_c(value handle)
{
  return query_count(handle, fns.query_pattern_count);
}

CAMLprim value sa_ts_query_capture_count_c(value handle)
{
  return query_count(handle, fns.query_capture_count);
}

/* -> (status, name); "" on error.  Handle is checked before the
 * index and before any buffer validation (OCaml copyOut runs only
 * on status OK, so ERR_HANDLE / ERR_INVALID leave the SA out_len
 * slot untouched, exactly as sci).  Index is the low 32 bits of
 * the SA argument; index >= capture_count is ERR_INVALID; a NULL
 * name from the core is ERR_IO.  The name is length-delimited by
 * the core, not assumed NUL-terminated. */
CAMLprim value sa_ts_query_capture_name_c(value handle, value index)
{
  struct query_entry *e = find_query((uint64_t)Int64_val(handle));
  uint32_t idx = (uint32_t)Int_val(index);
  uint32_t name_len = 0;
  const char *name;
  if (!e) return pair_status_string(TS_ERR_HANDLE, "", 0);
  if (idx >= fns.query_capture_count(e->raw))
    return pair_status_string(TS_ERR_INVALID, "", 0);
  name = fns.query_capture_name_for_id(e->raw, idx, &name_len);
  if (!name) return pair_status_string(TS_ERR_IO, "", 0);
  return pair_status_string(TS_OK, name, name_len);
}

/* -> (status, handle).  Out-slot null check + clearing in OCaml.
 * No core -> ERR_UNSUPPORTED; core allocation failure -> ERR_IO
 * (sci), registry allocation failure -> ERR_NOMEM. */
CAMLprim value sa_ts_query_cursor_new_c(value unit)
{
  void *raw;
  struct cursor_entry *e;
  (void)unit;
  if (!ensure_ts())
    return pair_status_handle(TS_ERR_UNSUPPORTED, 0);
  raw = fns.query_cursor_new();
  if (!raw)
    return pair_status_handle(TS_ERR_IO, 0);
  e = malloc(sizeof(*e));
  if (!e) {
    fns.query_cursor_delete(raw);
    return pair_status_handle(TS_ERR_NOMEM, 0);
  }
  e->handle = next_handle++;
  e->raw = raw;
  e->tree_handle = 0;
  e->has_match = 0;
  memset(&e->match, 0, sizeof(e->match));
  e->next = cursors;
  cursors = e;
  return pair_status_handle(TS_OK, e->handle);
}

CAMLprim value sa_ts_query_cursor_free_c(value handle)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct cursor_entry **cp = &cursors;
  while (*cp && (*cp)->handle != h) cp = &(*cp)->next;
  if (!*cp) return Val_int(TS_ERR_HANDLE);
  {
    struct cursor_entry *e = *cp;
    *cp = e->next;
    fns.query_cursor_delete(e->raw);
    free(e);
  }
  return Val_int(TS_OK);
}

/* Handle checks in sci's order: cursor, then query, then node.
 * Binds the cursor to the query and the node's tree and clears any
 * current match, so match_capture is ERR_INVALID until the next
 * successful next_match.  No check that the query's grammar matches
 * the tree's (sci does not check either). */
CAMLprim value sa_ts_query_exec_c(value cursor, value query, value node)
{
  struct cursor_entry *c = find_cursor((uint64_t)Int64_val(cursor));
  struct query_entry *q;
  struct node_entry *n;
  if (!c) return Val_int(TS_ERR_HANDLE);
  q = find_query((uint64_t)Int64_val(query));
  if (!q) return Val_int(TS_ERR_HANDLE);
  n = find_node((uint64_t)Int64_val(node));
  if (!n) return Val_int(TS_ERR_HANDLE);
  fns.query_cursor_exec(c->raw, q->raw, n->node);
  c->tree_handle = n->tree_handle;
  c->has_match = 0;
  return Val_int(TS_OK);
}

/* -> (status, has, pattern_index, capture_count).  Out slots are
 * cleared in OCaml before the call, so ERR_HANDLE leaves zeros.
 * Exhaustion (including next_match before any exec, where the core
 * cursor simply has nothing) is (OK, 0, 0, 0), not an error, and
 * clears the current match. */
CAMLprim value sa_ts_query_next_match_c(value cursor)
{
  struct cursor_entry *c = find_cursor((uint64_t)Int64_val(cursor));
  TSQueryMatch match;
  if (!c) return quad_status_u32_u32_u32(TS_ERR_HANDLE, 0, 0, 0);
  if (!fns.query_cursor_next_match(c->raw, &match)) {
    c->has_match = 0;
    return quad_status_u32_u32_u32(TS_OK, 0, 0, 0);
  }
  c->match = match;
  c->has_match = 1;
  return quad_status_u32_u32_u32(TS_OK, 1, match.pattern_index,
                                 match.capture_count);
}

/* -> (status, node_handle, capture_index).  Out slots cleared in
 * OCaml.  No current match -> ERR_INVALID; index >= capture_count
 * is (OK, 0, 0) -- absent capture, like an absent child -- while a
 * NULL captures array from the core is ERR_IO.  Each successful
 * call registers a fresh node handle owned by the exec node's
 * tree (free it with node_free or let tree_free drop it); on
 * ERR_NOMEM the capture index is not reported, as in sci. */
CAMLprim value sa_ts_query_match_capture_c(value cursor, value index)
{
  struct cursor_entry *c = find_cursor((uint64_t)Int64_val(cursor));
  uint32_t idx = (uint32_t)Int_val(index);
  TSQueryCapture capture;
  uint64_t nh;
  if (!c) return triple_status_handle_u32(TS_ERR_HANDLE, 0, 0);
  if (!c->has_match)
    return triple_status_handle_u32(TS_ERR_INVALID, 0, 0);
  if (idx >= c->match.capture_count)
    return triple_status_handle_u32(TS_OK, 0, 0);
  if (!c->match.captures)
    return triple_status_handle_u32(TS_ERR_IO, 0, 0);
  capture = c->match.captures[idx];
  nh = register_node(capture.node, c->tree_handle);
  if (!nh) return triple_status_handle_u32(TS_ERR_NOMEM, 0, 0);
  return triple_status_handle_u32(TS_OK, nh, capture.index);
}

/* Ten OCaml arguments, so both the native and bytecode entry points
 * are provided (see ts.ml).  All nine edit fields are the low 32
 * bits of the SA arguments.  Registry-only: unknown tree is
 * ERR_HANDLE even with no core.  No consistency validation of
 * bytes/points, as in sci -- a garbage edit is the caller's bug and
 * the core's problem.  The tree's source copy is NOT updated. */
CAMLprim value sa_ts_tree_edit_c(value handle, value start_byte,
                                value old_end_byte, value new_end_byte,
                                value start_row, value start_col,
                                value old_end_row, value old_end_col,
                                value new_end_row, value new_end_col)
{
  struct tree_entry *e = find_tree((uint64_t)Int64_val(handle));
  TSInputEdit edit;
  if (!e) return Val_int(TS_ERR_HANDLE);
  edit.start_byte = (uint32_t)Int_val(start_byte);
  edit.old_end_byte = (uint32_t)Int_val(old_end_byte);
  edit.new_end_byte = (uint32_t)Int_val(new_end_byte);
  edit.start_point.row = (uint32_t)Int_val(start_row);
  edit.start_point.column = (uint32_t)Int_val(start_col);
  edit.old_end_point.row = (uint32_t)Int_val(old_end_row);
  edit.old_end_point.column = (uint32_t)Int_val(old_end_col);
  edit.new_end_point.row = (uint32_t)Int_val(new_end_row);
  edit.new_end_point.column = (uint32_t)Int_val(new_end_col);
  fns.tree_edit(e->raw, &edit);
  return Val_int(TS_OK);
}

CAMLprim value sa_ts_tree_edit_bytecode(value *argv, int argn)
{
  (void)argn;
  return sa_ts_tree_edit_c(argv[0], argv[1], argv[2], argv[3], argv[4],
                           argv[5], argv[6], argv[7], argv[8], argv[9]);
}

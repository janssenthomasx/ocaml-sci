/* sa_ts_* interpreter helpers, batch A (core parse/node surface, 22
 * externs): dlopen libtree-sitter + grammar .so files, mirroring sci
 * src/runtime/sa_tree_sitter.zig.  The ASM backend cannot dlopen
 * (static syscall-only) and keeps the honest probe surface; this stub
 * gives the interpreter the real ts_* path when the core library is
 * present, ERR_UNSUPPORTED (8) / available=0 when absent, exactly as
 * sci.  Query (10 externs) and incremental parsing (2) are batch B.
 *
 * Shape follows the keyring precedent (lib/keyring_stubs.c): argument
 * validation and out-slot clearing stay in OCaml, in sci's order; this
 * file owns dlopen/dlsym, the handle registries, and the raw calls.
 * Unlike keyring, tree-sitter is stateful and TSNode is a 32-byte
 * struct passed by value, so the registries live here (as in sci):
 * parsers / trees / nodes are opaque u64 handles from one shared
 * counter starting at 1, never reused.  A tree owns a copy of its
 * source text (node_text reads from it); freeing a tree drops every
 * node handle registered against it.  Handles are per-type: passing a
 * tree handle where a node is expected is ERR_HANDLE (2), as in sci.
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
 *            node handle is live, because live entries hold raw
 *            pointers into the old library.  With live handles the
 *            old library (and its availability) is kept.  This exists
 *            so tests can inject a fake core/grammar fixture through
 *            SA_TREE_SITTER_DIR in a process that already probed
 *            sa_ts_available.  Grammar cache is dropped on reload.
 *   Deviation 3 (symbol set): sci requires all 33 core symbols
 *            (including query/tree_edit) before reporting available.
 *            Batch A requires only the 23 symbols it calls; a core
 *            missing query symbols reports available=1 here, 0 in
 *            sci.  Batch B closes this gap.  ts_language_version
 *            falls back to its newer name ts_language_abi_version.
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
 * One shared counter across all three types, starting at 1, never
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

static struct parser_entry *parsers = NULL;
static struct tree_entry *trees = NULL;
static struct node_entry *nodes = NULL;
static uint64_t next_handle = 1;

static int any_live_handles(void)
{
  return parsers != NULL || trees != NULL || nodes != NULL;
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
  if (!handle)
    handle = dlopen("libtree-sitter.so", RTLD_NOW | RTLD_LOCAL);
  if (!handle) /* deviation 1: distro soname */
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
 * Order: unsupported -> handle -> parse.  NULL tree (no language
 * set, timeout, cancellation) is ERR_INVALID, as in sci.  The tree
 * entry owns a copy of the source for node_text. */
CAMLprim value sa_ts_parse_c(value handle, value src)
{
  uint64_t h = (uint64_t)Int64_val(handle);
  struct parser_entry *p;
  void *raw;
  struct tree_entry *e;
  size_t len = caml_string_length(src);
  if (!ensure_ts())
    return pair_status_handle(TS_ERR_UNSUPPORTED, 0);
  p = find_parser(h);
  if (!p)
    return pair_status_handle(TS_ERR_HANDLE, 0);
  raw = fns.parse_string(p->raw, NULL, String_val(src), (uint32_t)len);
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

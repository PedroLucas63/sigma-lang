let c_runtime_mem =
  {|/* --- Sigma Deterministic Memory Runtime (RC + String Arena, no stop-the-world GC) --- */
#include <stdlib.h>
#ifdef SIGMA_DEBUG_MEM
static int64_t sgm_dbg_obj_allocs = 0;
static int64_t sgm_dbg_obj_frees = 0;
static int64_t sgm_dbg_fn_allocs = 0;
static int64_t sgm_dbg_fn_frees = 0;
static int64_t sgm_dbg_arena_bytes = 0;
#define SGM_DBG_OBJ_ALLOC() (sgm_dbg_obj_allocs++)
#define SGM_DBG_OBJ_FREE()  (sgm_dbg_obj_frees++)
#define SGM_DBG_FN_ALLOC()  (sgm_dbg_fn_allocs++)
#define SGM_DBG_FN_FREE()   (sgm_dbg_fn_frees++)
#define SGM_DBG_ARENA_ADD(n) (sgm_dbg_arena_bytes += (int64_t)(n))
#else
#define SGM_DBG_OBJ_ALLOC() ((void)0)
#define SGM_DBG_OBJ_FREE()  ((void)0)
#define SGM_DBG_FN_ALLOC()  ((void)0)
#define SGM_DBG_FN_FREE()   ((void)0)
#define SGM_DBG_ARENA_ADD(n) ((void)0)
#endif

/* Bump-pointer arena for dynamically allocated strings (concat, fmt, read_line). */
typedef struct sgm_arena_chunk {
  struct sgm_arena_chunk *next;
  size_t cap;
  size_t used;
  char data[];
} sgm_arena_chunk_t;

static sgm_arena_chunk_t *sgm_global_arena = NULL;

__attribute__((unused)) static void* sgm_arena_alloc(size_t n) {
  size_t aligned = (n + 7u) & ~7u;
  if (aligned == 0) aligned = 8u;
  sgm_arena_chunk_t *c = sgm_global_arena;
  if (!c || (c->cap - c->used) < aligned) {
    size_t chunk_cap = (aligned > 4096u) ? aligned : 4096u;
    c = (sgm_arena_chunk_t*)malloc(sizeof(sgm_arena_chunk_t) + chunk_cap);
    if (!c) { fprintf(stderr, "Runtime error: Out of memory\n"); exit(1); }
    c->next = sgm_global_arena;
    c->cap = chunk_cap;
    c->used = 0;
    sgm_global_arena = c;
    SGM_DBG_ARENA_ADD(sizeof(sgm_arena_chunk_t) + chunk_cap);
  }
  void *ptr = c->data + c->used;
  c->used += aligned;
  return ptr;
}

typedef struct {
  sgm_arena_chunk_t *chunk;
  size_t used;
} sgm_arena_mark_t;

__attribute__((unused)) static sgm_arena_mark_t sgm_arena_mark(void) {
  sgm_arena_mark_t m;
  m.chunk = sgm_global_arena;
  m.used = sgm_global_arena ? sgm_global_arena->used : 0;
  return m;
}

__attribute__((unused)) static void sgm_arena_reset(sgm_arena_mark_t m) {
  sgm_arena_chunk_t *c = sgm_global_arena;
  while (c && c != m.chunk) {
    sgm_arena_chunk_t *next = c->next;
    free(c);
    c = next;
  }
  sgm_global_arena = m.chunk;
  if (m.chunk) m.chunk->used = m.used;
}

__attribute__((unused)) static void sgm_arena_free_all(void) {
  sgm_arena_chunk_t *c = sgm_global_arena;
  while (c) {
    sgm_arena_chunk_t *next = c->next;
    free(c);
    c = next;
  }
  sgm_global_arena = NULL;
}

__attribute__((unused)) static char* sgm_str_alloc(size_t n) {
  return (char*)sgm_arena_alloc(n);
}

__attribute__((unused)) static void sgm_mem_cleanup_all(void) {
  sgm_arena_free_all();
#ifdef SIGMA_DEBUG_MEM
  fprintf(stderr, "[sigma-mem] obj allocs=%" PRId64 " frees=%" PRId64 " | fn allocs=%" PRId64 " frees=%" PRId64 " | arena_bytes=%" PRId64 "\n",
          sgm_dbg_obj_allocs, sgm_dbg_obj_frees, sgm_dbg_fn_allocs, sgm_dbg_fn_frees, sgm_dbg_arena_bytes);
#endif
}
|}

let c_runtime_rc =
  {|static void sgm_val_retain(sgm_val_t v);
static void sgm_val_release(sgm_val_t v);

__attribute__((unused)) static sgm_obj_t* sgm_obj_retain(sgm_obj_t *o) {
  if (o && o->rc > 0) o->rc++;
  return o;
}

__attribute__((unused)) static void sgm_obj_release(sgm_obj_t *o) {
  if (!o || o->rc <= 0) return;
  o->rc--;
  if (o->rc == 0) {
    o->alive = false;
    if (o->items) { free(o->items); o->items = NULL; o->len = 0; }
    o->weak_rc--;
    if (o->weak_rc == 0) free(o);
    SGM_DBG_OBJ_FREE();
  }
}

__attribute__((unused)) static sgm_val_t sgm_weak_retain(sgm_val_t v) {
  if (v.tag == SGM_TAG_OBJ && v.u.obj && v.u.obj->weak_rc > 0) v.u.obj->weak_rc++;
  return v;
}

__attribute__((unused)) static void sgm_weak_release(sgm_val_t v) {
  if (v.tag == SGM_TAG_OBJ && v.u.obj && v.u.obj->weak_rc > 0) {
    v.u.obj->weak_rc--;
    if (v.u.obj->weak_rc == 0 && !v.u.obj->alive) free(v.u.obj);
  }
}

__attribute__((unused)) static sgm_val_t sgm_weak_read(sgm_val_t v) {
  if (v.tag == SGM_TAG_OBJ && v.u.obj && !v.u.obj->alive) return sgm_val_null();
  return v;
}

__attribute__((unused)) static sgm_fn_t* sgm_fn_retain(sgm_fn_t *f) {
  if (f && f->rc > 0) f->rc++;
  return f;
}

__attribute__((unused)) static void sgm_fn_release(sgm_fn_t *f) {
  if (!f || f->rc <= 0) return;
  f->rc--;
  if (f->rc == 0) {
    if (f->vals) free(f->vals);
    if (f->has) free(f->has);
    free(f);
    SGM_DBG_FN_FREE();
  }
}

__attribute__((unused)) static void sgm_val_retain(sgm_val_t v) {
  if (v.tag == SGM_TAG_OBJ) (void)sgm_obj_retain(v.u.obj);
  else if (v.tag == SGM_TAG_FN) (void)sgm_fn_retain(v.u.fn);
}

__attribute__((unused)) static void sgm_val_release(sgm_val_t v) {
  if (v.tag == SGM_TAG_OBJ) sgm_obj_release(v.u.obj);
  else if (v.tag == SGM_TAG_FN) sgm_fn_release(v.u.fn);
}

__attribute__((unused)) static sgm_val_t sgm_fn_invoke_tmp(sgm_fn_t *g) {
  sgm_val_t r = g->fp(g->vals, g);
  sgm_fn_release(g);
  return r;
}

__attribute__((unused)) static uint64_t sgm_hash_mix(uint64_t h, uint64_t x) {
  return (h ^ x) * UINT64_C(0x100000001b3);
}

__attribute__((unused)) static uint64_t sgm_hash_str(const char *s) {
  uint64_t h = UINT64_C(0xcbf29ce484222325);
  if (!s) return h;
  for (const unsigned char *p = (const unsigned char*)s; *p; p++) {
    h = sgm_hash_mix(h, (uint64_t)*p);
  }
  return h;
}
|}

let c_runtime_object_root =
  {|static bool _sgm_is_subtype(const char *actual, const char *target);
__attribute__((unused)) static int64_t sgm_val_hash(sgm_val_t v) {
  switch (v.tag) {
    case SGM_TAG_I64: return (int64_t)sgm_hash_mix(UINT64_C(0x9e3779b97f4a7c15), (uint64_t)v.u.i64);
    case SGM_TAG_F32: { uint32_t bits = 0; memcpy(&bits, &v.u.f32, sizeof(bits)); return (int64_t)sgm_hash_mix(UINT64_C(0x9e3779b97f4a7c15), (uint64_t)bits); }
    case SGM_TAG_F64: { uint64_t bits = 0; memcpy(&bits, &v.u.f64, sizeof(bits)); return (int64_t)sgm_hash_mix(UINT64_C(0x9e3779b97f4a7c15), bits); }
    case SGM_TAG_DEC: return (int64_t)sgm_hash_str(sgm_fmt_dec(v.u.dec));
    case SGM_TAG_BOOL: return v.u.b ? INT64_C(1231) : INT64_C(1237);
    case SGM_TAG_CHAR:
    case SGM_TAG_STR: return (int64_t)sgm_hash_str(v.u.str);
    case SGM_TAG_OBJ: {
      sgm_obj_t *o = v.u.obj;
      if (!o) return 0;
      if (o->kind == 2) return (int64_t)(uintptr_t)o;
      uint64_t h = o->type_name ? sgm_hash_str(o->type_name) : UINT64_C(0xcbf29ce484222325);
      for (int64_t i = 0; i < o->len; i++) h = sgm_hash_mix(h, (uint64_t)sgm_val_hash(o->items[i]));
      return (int64_t)h;
    }
    case SGM_TAG_FN: return (int64_t)(uintptr_t)v.u.fn;
    case SGM_TAG_REF: return (int64_t)(uintptr_t)v.u.ref_ptr;
    case SGM_TAG_NULL: return 0;
  }
  return 0;
}

__attribute__((unused)) static const char* sgm_obj_to_str(sgm_val_t v) { return sgm_fmt_val(v); }
__attribute__((unused)) static bool sgm_obj_equals(sgm_val_t a, sgm_val_t b) { return sgm_val_eq(a, b); }
__attribute__((unused)) static int64_t sgm_obj_hash(sgm_val_t v) { return sgm_val_hash(v); }

__attribute__((unused)) static bool sgm_is_type_val(sgm_val_t v, const char *target) {
  if (v.tag == SGM_TAG_NULL) return false;
  if (strcmp(target, "object") == 0) return true;
  if (strcmp(target, "int") == 0) return v.tag == SGM_TAG_I64;
  if (strcmp(target, "float") == 0) return v.tag == SGM_TAG_F32;
  if (strcmp(target, "double") == 0) return v.tag == SGM_TAG_F64;
  if (strcmp(target, "decimal") == 0) return v.tag == SGM_TAG_DEC;
  if (strcmp(target, "bool") == 0) return v.tag == SGM_TAG_BOOL;
  if (strcmp(target, "char") == 0) return v.tag == SGM_TAG_CHAR;
  if (strcmp(target, "str") == 0) return v.tag == SGM_TAG_STR;
  if (v.tag == SGM_TAG_OBJ && v.u.obj && v.u.obj->type_name) {
    return _sgm_is_subtype(v.u.obj->type_name, target);
  }
  return false;
}

__attribute__((unused)) static sgm_val_t sgm_cast_val(sgm_val_t v, const char *target) {
  if (sgm_is_type_val(v, target)) return v;
  fprintf(stderr, "Runtime error: invalid cast to '%s'\n", target);
  exit(1);
}

__attribute__((unused)) static sgm_val_t sgm_as_val(sgm_val_t v, const char *target) {
  return sgm_is_type_val(v, target) ? v : sgm_val_null();
}
|}

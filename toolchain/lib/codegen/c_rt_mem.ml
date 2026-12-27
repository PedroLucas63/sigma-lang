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
    if (o->items) free(o->items);
    free(o);
    SGM_DBG_OBJ_FREE();
  }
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
|}

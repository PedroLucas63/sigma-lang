let c_runtime_exn =
  {|#include <setjmp.h>
static jmp_buf _sgm_exn_bufs[256];
static volatile int _sgm_exn_top = 0;
static sgm_val_t _sgm_cur_exn;

__attribute__((unused)) static void sgm_throw(sgm_val_t ex) {
  _sgm_cur_exn = ex;
  if (_sgm_exn_top > 0) {
    int idx = --_sgm_exn_top;
    longjmp(_sgm_exn_bufs[idx], 1);
  }
  const char *tname = (ex.tag == SGM_TAG_OBJ && ex.u.obj && ex.u.obj->type_name) ? ex.u.obj->type_name : "Exception";
  const char *msg = (ex.tag == SGM_TAG_OBJ && ex.u.obj && ex.u.obj->len > 0 && ex.u.obj->items[0].tag == SGM_TAG_STR) ? ex.u.obj->items[0].u.str : "";
  fprintf(stderr, "Unhandled Exception: %s: %s\n", tname, msg);
  exit(1);
}
|}

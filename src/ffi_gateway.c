#include <setjmp.h>
#include <stdbool.h>

extern void ffi_call(void *cif, void (*address)(void), void *ret, void **args);
extern bool k1_run_callback(void *ret, void **args, void *address, jmp_buf **escape);

bool k1_ffi_call(void *cif, void (*address)(void), void *ret, void **args, jmp_buf **escape) {
  jmp_buf here;
  *escape = &here;
  if (_setjmp(here)) return false;
  ffi_call(cif, address, ret, args);
  return true;
}

void k1_callback_entry(void *cif, void *ret, void **args, void *address) {
  jmp_buf *escape;
  (void)cif;
  if (!k1_run_callback(ret, args, address, &escape)) _longjmp(*escape, 1);
}

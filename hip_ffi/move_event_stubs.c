/* Moves on the state of a delimited event, and destroys the event if that was its last use.

   The state is an OCaml [int Atomic.t]: twice the number of calls on the event right now, plus 1
   once the event is released. Whoever brings it to 1 destroys the event, which nobody can use or
   release then. If HIP refuses, the state goes back to 0, and the event is as before its release.

   It is one stub so that no OCaml code runs on this thread between these steps, nor, in the
   caller, just before them: a finalizer or a signal handler that raises there would leave a call
   counted that is over, an event claimed that nobody destroys, or one destroyed that can be
   released again. OCaml runs them also at calls and loops. So nothing here raises, and the result
   is immediate: that is why it enters the blocking section without running the pending signal
   handlers. It releases the runtime lock as every ordinary HIP call does. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>

typedef hipError_t (*event_destroy_fn)(hipEvent_t);

/* [v_destruction] is a pair of addresses: hipEventDestroy and the event. [v_step] is 1 to release
   the event, which does nothing if it is released already, or -2 to end a call on it. Returns the
   hipError_t of the destruction, or -1 if there was none.

   Both the old and the new state are immediate, so the GC need not know of the write. */
value hipjit_hip_move_event(value v_state, value v_destruction, value v_step) {
  CAMLparam1(v_state);
  event_destroy_fn event_destroy = (event_destroy_fn)Nativeint_val(Field(v_destruction, 0));
  hipEvent_t event = (hipEvent_t)Nativeint_val(Field(v_destruction, 1));
  intnat step = Long_val(v_step), next;
  value state = __atomic_load_n(&Field(v_state, 0), __ATOMIC_SEQ_CST);
  hipError_t status;

  do {
    if (step == 1 && (Long_val(state) & 1)) CAMLreturn(Val_int(-1));
    next = Long_val(state) + step;
  } while (!__atomic_compare_exchange_n(&Field(v_state, 0), &state, Val_long(next), 0,
                                        __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST));
  if (next != 1) CAMLreturn(Val_int(-1));

  caml_enter_blocking_section_no_pending();
  status = event_destroy(event);
  caml_leave_blocking_section();
  if (status != hipSuccess) __atomic_store_n(&Field(v_state, 0), Val_long(0), __ATOMIC_SEQ_CST);
  CAMLreturn(Val_int(status));
}

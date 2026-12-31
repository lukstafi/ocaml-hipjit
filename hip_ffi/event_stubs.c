/* The HIP calls on a delimited event, which a release can meet at any time: by a finalizer, before
   or after the call, or by another thread, also during it.

   Each event has a lock. A call that uses the event holds it shared, from the test whether the event
   is released until HIP has answered, and the release holds it exclusively. So a release waits for
   the calls in progress on other threads, and whoever comes after it makes no HIP call. The mark is
   set right after HIP's answer, so no exception can hide that answer, and after a refusal the event
   is as it was.

   A wait for the lock ends: its holder is in HIP, and what HIP can wait for there is the device's
   work, never OCaml code (hipjit binds no function that registers a host callback). In particular
   no finalizer can find the lock held by its own thread. For that, the lock is only held without the
   runtime lock, and nothing here runs OCaml code: hence the blocking section that does not run the
   pending signal handlers. */

#include <stdlib.h>

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>

#ifdef _WIN32
#include <windows.h>
typedef SRWLOCK event_lock;
typedef volatile LONG event_mark;
#define init_lock(lock) (InitializeSRWLock(lock), 0)
#define destroy_lock(lock) ((void)(lock))
#define share(lock) AcquireSRWLockShared(lock)
#define unshare(lock) ReleaseSRWLockShared(lock)
#define exclude(lock) AcquireSRWLockExclusive(lock)
#define unexclude(lock) ReleaseSRWLockExclusive(lock)
#define set_mark(mark) ((void)InterlockedExchange(mark, 1))
#define read_mark(mark) (InterlockedCompareExchange(mark, 0, 0) != 0)
#else
#include <pthread.h>
typedef pthread_rwlock_t event_lock;
typedef int event_mark;
#define init_lock(lock) pthread_rwlock_init(lock, NULL)
#define destroy_lock(lock) pthread_rwlock_destroy(lock)
#define share(lock) pthread_rwlock_rdlock(lock)
#define unshare(lock) pthread_rwlock_unlock(lock)
#define exclude(lock) pthread_rwlock_wrlock(lock)
#define unexclude(lock) pthread_rwlock_unlock(lock)
#define set_mark(mark) __atomic_store_n(mark, 1, __ATOMIC_SEQ_CST)
#define read_mark(mark) (__atomic_load_n(mark, __ATOMIC_SEQ_CST) != 0)
#endif

typedef struct {
  event_lock lock;
  event_mark released; /* Written with the lock held exclusively. */
} event_state;

/* The state is not in the OCaml heap, where the collector could move it. */
#define State_val(v) (*(event_state **)Data_custom_val(v))

static void finalize_state(value v_state) {
  event_state *state = State_val(v_state);
  if (state == NULL) return;
  destroy_lock(&state->lock);
  free(state);
}

static struct custom_operations state_operations = {
    .identifier = "hipjit.event_state",
    .finalize = finalize_state,
    .compare = custom_compare_default,
    .hash = custom_hash_default,
    .serialize = custom_serialize_default,
    .deserialize = custom_deserialize_default,
    .compare_ext = custom_compare_ext_default,
    .fixed_length = custom_fixed_length_default,
};

value hipjit_hip_new_event_state(value v_unit) {
  value v_state = caml_alloc_custom(&state_operations, sizeof(event_state *), 0, 1);
  event_state *state = malloc(sizeof *state);
  (void)v_unit;
  State_val(v_state) = NULL;
  if (state != NULL && init_lock(&state->lock) != 0) {
    free(state);
    state = NULL;
  }
  if (state == NULL) caml_raise_out_of_memory();
  state->released = 0;
  State_val(v_state) = state;
  return v_state;
}

/* Without the lock: a caller that holds the runtime lock must not wait here for a release that
   waits for a call in progress. */
value hipjit_hip_event_is_released(value v_state) {
  return Val_bool(read_mark(&State_val(v_state)->released));
}

/* What each call returns: whether HIP was called, and whether it answered other than with success.
   Only then does the caller read the answer from [v_status], which allocates. */
#define OUTCOME(called, result) Val_int(!(called) ? 0 : (result) == hipSuccess ? 1 : 2)

typedef hipError_t (*event_fn)(hipEvent_t);
typedef hipError_t (*wait_event_fn)(hipStream_t, hipEvent_t, unsigned int);

/* All but the state are addresses. [v_function] is hipEventQuery or hipEventSynchronize. */
value hipjit_hip_use_event(value v_function, value v_state, value v_event, value v_status) {
  CAMLparam1(v_state);
  event_fn function = (event_fn)Nativeint_val(v_function);
  event_state *state = State_val(v_state);
  hipEvent_t event = (hipEvent_t)Nativeint_val(v_event);
  hipError_t *status = (hipError_t *)Nativeint_val(v_status);
  hipError_t result = hipSuccess;
  int called;

  caml_enter_blocking_section_no_pending();
  share(&state->lock);
  called = !read_mark(&state->released);
  if (called) result = function(event);
  unshare(&state->lock);
  caml_leave_blocking_section();
  *status = result;
  CAMLreturn(OUTCOME(called, result));
}

/* The same for hipStreamWaitEvent. */
value hipjit_hip_wait_event(value v_function, value v_state, value v_event, value v_status,
                            value v_stream) {
  CAMLparam1(v_state);
  wait_event_fn function = (wait_event_fn)Nativeint_val(v_function);
  event_state *state = State_val(v_state);
  hipEvent_t event = (hipEvent_t)Nativeint_val(v_event);
  hipStream_t stream = (hipStream_t)Nativeint_val(v_stream);
  hipError_t *status = (hipError_t *)Nativeint_val(v_status);
  hipError_t result = hipSuccess;
  int called;

  caml_enter_blocking_section_no_pending();
  share(&state->lock);
  called = !read_mark(&state->released);
  if (called) result = function(stream, event, 0);
  unshare(&state->lock);
  caml_leave_blocking_section();
  *status = result;
  CAMLreturn(OUTCOME(called, result));
}

/* Releases the event by [v_function], hipEventDestroy. */
value hipjit_hip_release_event(value v_function, value v_state, value v_event, value v_status) {
  CAMLparam1(v_state);
  event_fn function = (event_fn)Nativeint_val(v_function);
  event_state *state = State_val(v_state);
  hipEvent_t event = (hipEvent_t)Nativeint_val(v_event);
  hipError_t *status = (hipError_t *)Nativeint_val(v_status);
  hipError_t result = hipSuccess;
  int called;

  caml_enter_blocking_section_no_pending();
  exclude(&state->lock);
  called = !read_mark(&state->released);
  if (called) result = function(event);
  if (called && result == hipSuccess) set_mark(&state->released);
  unexclude(&state->lock);
  caml_leave_blocking_section();
  *status = result;
  CAMLreturn(OUTCOME(called, result));
}

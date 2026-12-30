/* Frees memory on the default stream of its own device and makes the previous device current again.
   HIP takes the NULL stream as the current device's.

   It is one stub so that no OCaml code runs on this thread between the calls: a finalizer or a
   signal handler that raises there could leave the wrong device current, or lose whether HIP freed
   the memory. So nothing here raises: that is why it enters the blocking section without running
   the pending signal handlers. It releases the runtime lock because the free can wait for the
   device. The current device is the thread's own, so other threads do not matter. */

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/signals.h>

typedef hipError_t (*pointer_get_attribute_fn)(void *, hipPointer_attribute, hipDeviceptr_t);
typedef hipError_t (*get_device_fn)(int *);
typedef hipError_t (*set_device_fn)(int);
typedef hipError_t (*free_async_fn)(void *, hipStream_t);

/* The arguments are a tuple of addresses: the functions in the order of the typedefs, the memory,
   and five hipError_t to fill. Returns the number of calls made (attribute query, device query,
   switch, free, switch back), negated if the memory is not freed.

   NULL is an allocation of no bytes. HIP accepts its free, but it has no device to ask for: the
   free is then the only call. */
value hipjit_hip_free_on_own_device(value v_args) {
  pointer_get_attribute_fn pointer_get_attribute =
      (pointer_get_attribute_fn)Nativeint_val(Field(v_args, 0));
  get_device_fn get_device = (get_device_fn)Nativeint_val(Field(v_args, 1));
  set_device_fn set_device = (set_device_fn)Nativeint_val(Field(v_args, 2));
  free_async_fn free_async = (free_async_fn)Nativeint_val(Field(v_args, 3));
  void *memory = (void *)Nativeint_val(Field(v_args, 4));
  hipError_t *statuses = (hipError_t *)Nativeint_val(Field(v_args, 5));
  int own = 0, previous = 0, made, freed = 0;

  caml_enter_blocking_section_no_pending();
  made = 1;
  if (memory == NULL) {
    statuses[0] = free_async(NULL, NULL);
    freed = statuses[0] == hipSuccess;
    goto done;
  }
  statuses[0] = pointer_get_attribute(&own, HIP_POINTER_ATTRIBUTE_DEVICE_ORDINAL, memory);
  if (statuses[0] != hipSuccess) goto done;
  made = 2;
  statuses[1] = get_device(&previous);
  if (statuses[1] != hipSuccess) goto done;
  made = 3;
  statuses[2] = set_device(own);
  if (statuses[2] != hipSuccess) goto done;
  made = 5;
  statuses[3] = free_async(memory, NULL);
  freed = statuses[3] == hipSuccess;
  statuses[4] = set_device(previous);
done:
  caml_leave_blocking_section();
  return Val_int(freed ? made : -made);
}

/* Has hipjit's loader look up a function of this file (linked with --wrap) in place of
   hipEventDestroy. It counts the destructions, also when hip_call_hook does not hear of them, and
   can refuse some in HIP's place. A second destruction of the event is counted but kept from HIP,
   which would crash. */

#include <string.h>

#include <hip/hip_runtime_api.h>

#define CAML_NAME_SPACE
#include <caml/custom.h>
#include <caml/mlvalues.h>

typedef hipError_t (*event_destroy_fn)(hipEvent_t);

static event_destroy_fn event_destroy;
static int destroyed = 0, refusals = 0;

static hipError_t counting_event_destroy(hipEvent_t event) {
  hipError_t status;
  if (refusals > 0) {
    refusals--;
    return hipErrorUnknown;
  }
  status = destroyed > 0 ? hipSuccess : event_destroy(event);
  if (status == hipSuccess) destroyed++;
  return status;
}

value __real_hipjit_dl_sym(value v_handle, value v_name);

value __wrap_hipjit_dl_sym(value v_handle, value v_name) {
  int found = strcmp(String_val(v_name), "hipEventDestroy") == 0;
  value v_address = __real_hipjit_dl_sym(v_handle, v_name);
  if (found) {
    event_destroy = (event_destroy_fn)Nativeint_val(v_address);
    *(intnat *)Data_custom_val(v_address) = (intnat)&counting_event_destroy;
  }
  return v_address;
}

/* Starts a count, for one event, of which HIP seems to refuse the first [v_refusals] releases. */
value count_event_destroys(value v_refusals) {
  destroyed = 0;
  refusals = Int_val(v_refusals);
  return Val_unit;
}

value event_destroys(value v_unit) {
  (void)v_unit;
  return Val_int(destroyed);
}

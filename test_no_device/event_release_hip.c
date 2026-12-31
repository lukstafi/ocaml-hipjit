/* A HIP runtime that watches over its events, for event_release.ml only: the functions that program
   calls, and no more.

   HIP crashes, or not, on a call that uses a destroyed event, and accepts a destruction during
   another thread's call. This one counts such misuses. An event is an entry of [events], never used
   again. All work is done at once. */

#include <unistd.h>

#include <hip/hip_runtime_api.h>

#define ADD(counter, n) __atomic_add_fetch(&(counter), n, __ATOMIC_SEQ_CST)
#define READ(counter) __atomic_load_n(&(counter), __ATOMIC_SEQ_CST)

/* Read and set by the test, while no other thread is here. */
int stub_creations = 0;
int stub_destructions = 0;
int stub_misuses = 0;   /* a call on a destroyed event, or a destruction during a call */
int stub_refusals = 0;  /* how many of the next destructions are refused */

typedef struct {
  int users;
  int destroyed;
} event_t;

static event_t events[1 << 16];
static char stream;

/* Set to 1, the next call on an event makes it 2 and lasts until it is 0. The test uses it while
   other threads are here, so by these functions. */
static int holding = 0;
int stub_get_hold(void) { return READ(holding); }
void stub_set_hold(int value) { __atomic_store_n(&holding, value, __ATOMIC_SEQ_CST); }

static void hold(void) {
  int armed = 1;
  if (__atomic_compare_exchange_n(&holding, &armed, 2, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST))
    while (READ(holding) != 0) usleep(100);
}

static hipError_t use(hipEvent_t handle) {
  event_t *event = (event_t *)handle;
  ADD(event->users, 1);
  if (READ(event->destroyed)) ADD(stub_misuses, 1);
  hold();
  if (READ(event->destroyed)) ADD(stub_misuses, 1);
  ADD(event->users, -1);
  return hipSuccess;
}

hipError_t hipInit(unsigned int flags) { return hipSuccess; }

hipError_t hipStreamCreateWithPriority(hipStream_t *result, unsigned int flags, int priority) {
  *result = (hipStream_t)&stream;
  return hipSuccess;
}

hipError_t hipStreamSynchronize(hipStream_t stream) { return hipSuccess; }
hipError_t hipStreamDestroy(hipStream_t stream) { return hipSuccess; }

hipError_t hipEventCreateWithFlags(hipEvent_t *event, unsigned flags) {
  int number = ADD(stub_creations, 1);
  if (number > (int)(sizeof events / sizeof *events)) return hipErrorOutOfMemory;
  *event = (hipEvent_t)&events[number - 1];
  return hipSuccess;
}

hipError_t hipEventRecord(hipEvent_t event, hipStream_t stream) { return use(event); }
hipError_t hipEventQuery(hipEvent_t event) { return use(event); }
hipError_t hipEventSynchronize(hipEvent_t event) { return use(event); }

hipError_t hipStreamWaitEvent(hipStream_t stream, hipEvent_t event, unsigned int flags) {
  return use(event);
}

hipError_t hipEventDestroy(hipEvent_t handle) {
  event_t *event = (event_t *)handle;
  if (READ(event->users) > 0 || READ(event->destroyed)) ADD(stub_misuses, 1);
  if (READ(stub_refusals) > 0) {
    ADD(stub_refusals, -1);
    return hipErrorUnknown;
  }
  ADD(event->destroyed, 1);
  hold();
  ADD(stub_destructions, 1);
  return hipSuccess;
}

/* A HIP runtime with two devices, for two_devices.ml only: the functions that program calls, and no
   more. A test that needs another HIP function belongs in test/, on a GPU.

   What it models is that the NULL stream of hipFreeAsync is the current device's, whatever the
   memory's device is. HIP accepts a free that reaches the wrong device's stream, so the stub
   does too, and counts it. Memory is one byte of [arena] per allocation, never used again. */

#include <hip/hip_runtime_api.h>

/* Read and set by the test. */
int stub_frees = 0;           /* accepted by hipFreeAsync */
int stub_misplaced_frees = 0; /* of these, not on the default stream of the memory's device */
int stub_refuse_frees = 0;    /* whether hipFreeAsync refuses */

static int current = 0;
static char arena[1 << 16];
static int owner[sizeof arena];
static size_t allocated = 0;

static hipError_t allocate(void **ptr, size_t size) {
  *ptr = NULL;
  if (size == 0) return hipSuccess;
  if (allocated == sizeof arena) return hipErrorOutOfMemory;
  owner[allocated] = current;
  *ptr = &arena[allocated++];
  return hipSuccess;
}

hipError_t hipInit(unsigned int flags) { return hipSuccess; }

hipError_t hipDeviceGet(hipDevice_t *device, int ordinal) {
  if (ordinal < 0 || ordinal > 1) return hipErrorInvalidDevice;
  *device = ordinal;
  return hipSuccess;
}

hipError_t hipSetDevice(int device) {
  if (device < 0 || device > 1) return hipErrorInvalidDevice;
  current = device;
  return hipSuccess;
}

hipError_t hipGetDevice(int *device) {
  *device = current;
  return hipSuccess;
}

hipError_t hipMalloc(void **ptr, size_t size) { return allocate(ptr, size); }

hipError_t hipMallocAsync(void **ptr, size_t size, hipStream_t stream) {
  return allocate(ptr, size);
}

hipError_t hipFree(void *ptr) { return hipSuccess; }

hipError_t hipPointerGetAttribute(void *data, hipPointer_attribute attribute, hipDeviceptr_t ptr) {
  /* As HIP does: memory of no bytes has no device. */
  if (ptr == NULL || attribute != HIP_POINTER_ATTRIBUTE_DEVICE_ORDINAL) return hipErrorInvalidValue;
  *(int *)data = owner[(char *)ptr - arena];
  return hipSuccess;
}

hipError_t hipFreeAsync(void *ptr, hipStream_t stream) {
  if (stub_refuse_frees) return hipErrorInvalidValue;
  stub_frees++;
  if (stream != NULL || (ptr != NULL && owner[(char *)ptr - arena] != current))
    stub_misplaced_frees++;
  return hipSuccess;
}

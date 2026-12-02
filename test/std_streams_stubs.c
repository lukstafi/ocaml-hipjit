/* For std_streams.ml: a C stderr of the program's own, which reports being closed. */

#define _GNU_SOURCE
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>

#include <stdio.h>
#include <unistd.h>

#if defined(__GLIBC__)
static FILE *original_stderr;

static ssize_t own_write(void *cookie, const char *buf, size_t size) {
  (void)cookie;
  return write(2, buf, size);
}

static int own_close(void *cookie) {
  static const char msg[] = "the program's C stderr was closed by someone else\n";
  (void)cookie;
  /* Straight to fd 1: this runs at exit, after OCaml flushed its channels. */
  if (write(1, msg, sizeof msg - 1) < 0) return -1;
  return 0;
}

/* std_streams_replace_stderr : unit -> bool. Whether stderr was replaced. */
value std_streams_replace_stderr(value unit) {
  cookie_io_functions_t io = {NULL, own_write, NULL, own_close};
  FILE *own = fopencookie(NULL, "w", io);
  (void)unit;
  if (own == NULL) return Val_false;
  setvbuf(own, NULL, _IONBF, 0);
  original_stderr = stderr;
  stderr = own;
  return Val_true;
}

value std_streams_restore_stderr(value unit) {
  (void)unit;
  if (original_stderr != NULL) stderr = original_stderr;
  return Val_unit;
}
#else
value std_streams_replace_stderr(value unit) {
  (void)unit;
  return Val_false;
}

value std_streams_restore_stderr(value unit) {
  (void)unit;
  return Val_unit;
}
#endif

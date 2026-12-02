/* Opening shared libraries by path and looking up their symbols, for Hipjit_loader. */

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <stdio.h>
#include <string.h>

#ifdef _WIN32
#include <stdlib.h>
#include <windows.h>
#else
#include <dlfcn.h>
#endif

/* hipjit_dl_open : string -> bool -> nativeint. The flag says the argument is a path to load with
   its own directory searched first for its dependencies (rather than a bare file name for the
   system's default search). Raises Failure with the system loader's message. */
value hipjit_dl_open(value v_file, value v_from_dir) {
  CAMLparam2(v_file, v_from_dir);
  void *handle;
#ifdef _WIN32
  const char *file = String_val(v_file);
  int n = MultiByteToWideChar(CP_UTF8, 0, file, -1, NULL, 0);
  wchar_t *wfile;
  DWORD err;
  char msg[512];
  if (n <= 0) caml_failwith("invalid file name");
  wfile = (wchar_t *)malloc(n * sizeof(wchar_t));
  if (wfile == NULL) caml_raise_out_of_memory();
  MultiByteToWideChar(CP_UTF8, 0, file, -1, wfile, n);
  /* LoadLibraryEx requires backslashes in paths. */
  for (int i = 0; i < n; i++)
    if (wfile[i] == L'/') wfile[i] = L'\\';
  /* LOAD_WITH_ALTERED_SEARCH_PATH: the library's own directory comes first when resolving the
     DLLs it imports (hiprtc-builtins next to hiprtc, rocm_kpack next to amdhip64). */
  handle = (void *)LoadLibraryExW(wfile, NULL,
                                  Bool_val(v_from_dir) ? LOAD_WITH_ALTERED_SEARCH_PATH : 0);
  err = GetLastError();
  free(wfile);
  if (handle == NULL) {
    int len = snprintf(msg, sizeof msg, "error %lu", (unsigned long)err);
    if (len > 0 && len < (int)sizeof msg - 3) {
      DWORD written =
          FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, err, 0,
                         msg + len + 2, (DWORD)(sizeof msg - len - 2), NULL);
      if (written > 0) {
        msg[len] = ':';
        msg[len + 1] = ' ';
        /* Drop the trailing newline and period FormatMessage adds. */
        len = (int)strlen(msg);
        while (len > 0 && (msg[len - 1] == '\n' || msg[len - 1] == '\r' || msg[len - 1] == ' ' ||
                           msg[len - 1] == '.'))
          msg[--len] = '\0';
      }
    }
    caml_failwith(msg);
  }
#else
  (void)v_from_dir;
  handle = dlopen(String_val(v_file), RTLD_LAZY | RTLD_LOCAL);
  if (handle == NULL) {
    const char *err = dlerror();
    caml_failwith(err != NULL ? err : "dlopen failed");
  }
#endif
  CAMLreturn(caml_copy_nativeint((intnat)handle));
}

/* hipjit_dl_sym : nativeint -> string -> nativeint; 0 when the symbol is absent. */
value hipjit_dl_sym(value v_handle, value v_name) {
  CAMLparam2(v_handle, v_name);
  void *handle = (void *)Nativeint_val(v_handle);
  void *sym;
#ifdef _WIN32
  sym = (void *)GetProcAddress((HMODULE)handle, String_val(v_name));
#else
  sym = dlsym(handle, String_val(v_name));
#endif
  CAMLreturn(caml_copy_nativeint((intnat)sym));
}

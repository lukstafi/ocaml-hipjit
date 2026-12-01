/* Provenance queries that the HIP API itself does not answer: which shared objects the process
   loader actually selected, and (on Windows) the AMD display driver's identity from the registry.
   Both are best-effort: on failure they return an empty list rather than raising. */

#if !defined(_WIN32) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE /* dl_iterate_phdr, realpath; must precede every system header. */
#endif

#include <stdlib.h>
#include <string.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

/* Prepends [s] to the OCaml list [*list]. */
static void cons_string(value *list, const char *s) {
  CAMLparam0();
  CAMLlocal2(str, cell);
  str = caml_copy_string(s);
  cell = caml_alloc_small(2, 0);
  Field(cell, 0) = str;
  Field(cell, 1) = *list;
  *list = cell;
  CAMLreturn0;
}

#ifdef _WIN32

#ifndef PSAPI_VERSION
#define PSAPI_VERSION 2 /* EnumProcessModules -> K32EnumProcessModules in kernel32. */
#endif
#include <windows.h>
#include <psapi.h>
#ifdef _MSC_VER
#pragma comment(lib, "advapi32.lib")
#endif

static char *utf8_of_wide(const wchar_t *w) {
  int n = WideCharToMultiByte(CP_UTF8, 0, w, -1, NULL, 0, NULL, NULL);
  if (n <= 0) return NULL;
  char *s = malloc(n);
  if (s == NULL) return NULL;
  if (WideCharToMultiByte(CP_UTF8, 0, w, -1, s, n, NULL, NULL) <= 0) {
    free(s);
    return NULL;
  }
  return s;
}

value hipjit_loaded_modules(value unit) {
  CAMLparam1(unit);
  CAMLlocal1(result);
  result = Val_emptylist;
  HANDLE process = GetCurrentProcess();
  DWORD needed = 0;
  if (!EnumProcessModules(process, NULL, 0, &needed) || needed == 0) CAMLreturn(result);
  HMODULE *modules = malloc(needed);
  if (modules == NULL) CAMLreturn(result);
  DWORD got = 0;
  if (EnumProcessModules(process, modules, needed, &got)) {
    if (got > needed) got = needed;
    for (DWORD i = 0; i < got / sizeof(HMODULE); i++) {
      wchar_t path[32768];
      DWORD len = GetModuleFileNameW(modules[i], path, sizeof(path) / sizeof(path[0]));
      if (len == 0 || len >= sizeof(path) / sizeof(path[0])) continue;
      char *s = utf8_of_wide(path);
      if (s != NULL) {
        cons_string(&result, s);
        free(s);
      }
    }
  }
  free(modules);
  CAMLreturn(result);
}

/* Reads a REG_SZ value of [key] as UTF-8; NULL when absent. */
static char *reg_string(HKEY key, const wchar_t *name) {
  DWORD size = 0;
  if (RegGetValueW(key, NULL, name, RRF_RT_REG_SZ, NULL, NULL, &size) != ERROR_SUCCESS) return NULL;
  wchar_t *buf = malloc(size + sizeof(wchar_t));
  if (buf == NULL) return NULL;
  if (RegGetValueW(key, NULL, name, RRF_RT_REG_SZ, NULL, buf, &size) != ERROR_SUCCESS) {
    free(buf);
    return NULL;
  }
  char *s = utf8_of_wide(buf);
  free(buf);
  return s;
}

/* The display-adapter class: one numbered subkey per installed adapter driver. Returns a flat
   list [subkey; field; value; subkey; field; value; ...] for AMD adapters, in reverse order. */
value hipjit_windows_display_drivers(value unit) {
  CAMLparam1(unit);
  CAMLlocal1(result);
  result = Val_emptylist;
  static const wchar_t *class_key =
      L"SYSTEM\\CurrentControlSet\\Control\\Class\\{4d36e968-e325-11ce-bfc1-08002be10318}";
  static const wchar_t *fields[] = {L"DriverDesc",       L"DriverVersion", L"DriverDate",
                                    L"RadeonSoftwareVersion", L"MatchingDeviceId"};
  HKEY root;
  if (RegOpenKeyExW(HKEY_LOCAL_MACHINE, class_key, 0, KEY_READ, &root) != ERROR_SUCCESS)
    CAMLreturn(result);
  for (DWORD i = 0;; i++) {
    wchar_t sub[256];
    DWORD sub_len = sizeof(sub) / sizeof(sub[0]);
    LONG rc = RegEnumKeyExW(root, i, sub, &sub_len, NULL, NULL, NULL, NULL);
    if (rc == ERROR_NO_MORE_ITEMS) break;
    if (rc != ERROR_SUCCESS) continue;
    HKEY adapter;
    /* Some subkeys (e.g. "Properties") deny access; skip them. */
    if (RegOpenKeyExW(root, sub, 0, KEY_READ, &adapter) != ERROR_SUCCESS) continue;
    char *provider = reg_string(adapter, L"ProviderName");
    int is_amd = provider != NULL && (strstr(provider, "Advanced Micro Devices") != NULL ||
                                      strncmp(provider, "AMD", 3) == 0);
    free(provider);
    if (is_amd) {
      char *sub_utf8 = utf8_of_wide(sub);
      for (size_t f = 0; sub_utf8 != NULL && f < sizeof(fields) / sizeof(fields[0]); f++) {
        char *v = reg_string(adapter, fields[f]);
        char *field_utf8 = utf8_of_wide(fields[f]);
        if (v != NULL && field_utf8 != NULL) {
          cons_string(&result, sub_utf8);
          cons_string(&result, field_utf8);
          cons_string(&result, v);
        }
        free(v);
        free(field_utf8);
      }
      free(sub_utf8);
    }
    RegCloseKey(adapter);
  }
  RegCloseKey(root);
  CAMLreturn(result);
}

#else /* !_WIN32 */

#if defined(__linux__) || defined(__FreeBSD__) || defined(__NetBSD__) || defined(__OpenBSD__)
#include <limits.h>
#include <link.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/stat.h>
#ifdef __linux__
#include <sys/sysmacros.h>
#endif

struct object {
  char *name;          /* As the loader recorded it; may be a symlink or a relative path. */
  uintptr_t load_addr; /* An address inside the object's first loadable segment. */
};

struct objects {
  struct object *items;
  size_t len, cap;
};

static int collect(struct dl_phdr_info *info, size_t size, void *data) {
  (void)size;
  struct objects *acc = data;
  if (info->dlpi_name == NULL || info->dlpi_name[0] == '\0') return 0;
  uintptr_t addr = 0;
  int found = 0;
  for (int i = 0; i < info->dlpi_phnum && !found; i++)
    if (info->dlpi_phdr[i].p_type == PT_LOAD) {
      addr = (uintptr_t)info->dlpi_addr + (uintptr_t)info->dlpi_phdr[i].p_vaddr;
      found = 1;
    }
  if (!found) return 0;
  char *name = strdup(info->dlpi_name);
  if (name == NULL) return 0;
  if (acc->len == acc->cap) {
    size_t cap = acc->cap ? 2 * acc->cap : 64;
    struct object *items = realloc(acc->items, cap * sizeof(struct object));
    if (items == NULL) {
      free(name);
      return 0;
    }
    acc->items = items;
    acc->cap = cap;
  }
  acc->items[acc->len].name = name;
  acc->items[acc->len].load_addr = addr;
  acc->len++;
  return 0;
}

#ifdef __linux__
/* The file actually mapped at [addr], from /proc/self/maps: the kernel records the mapped file's
   path when it is mapped (symlinks resolved), with " (deleted)" appended once it is unlinked or
   replaced. Returns a malloc'ed path only when that path still names the very file that is mapped
   (same device and inode, and not deleted); NULL otherwise. Unlike realpath() on the loader's
   name, this cannot report a library that an upgrade installed after the process loaded the old
   one. */
static char *mapped_file(FILE *maps, uintptr_t addr) {
  char *line = NULL;
  size_t cap = 0;
  char *result = NULL;
  rewind(maps);
  while (getline(&line, &cap, maps) != -1) {
    unsigned long start, end, offset, inode;
    unsigned int dev_major, dev_minor;
    char perms[8];
    int path_at = 0;
    if (sscanf(line, "%lx-%lx %7s %lx %x:%x %lu %n", &start, &end, perms, &offset, &dev_major,
               &dev_minor, &inode, &path_at) < 7)
      continue;
    if (addr < start || addr >= end) continue;
    char *path = line + path_at;
    size_t n = strlen(path);
    while (n > 0 && (path[n - 1] == '\n' || path[n - 1] == ' ')) path[--n] = '\0';
    static const char deleted[] = " (deleted)";
    size_t dl = sizeof(deleted) - 1;
    struct stat st;
    if (n > 0 && path[0] == '/' && inode != 0 && !(n >= dl && strcmp(path + n - dl, deleted) == 0) &&
        stat(path, &st) == 0 && (unsigned long)st.st_ino == inode &&
        major(st.st_dev) == dev_major && minor(st.st_dev) == dev_minor)
      result = strdup(path);
    break;
  }
  free(line);
  return result;
}
#endif

value hipjit_loaded_modules(value unit) {
  CAMLparam1(unit);
  CAMLlocal1(result);
  result = Val_emptylist;
  /* Collect first: allocating OCaml values inside the callback would run under the loader lock. */
  struct objects acc = {NULL, 0, 0};
  dl_iterate_phdr(collect, &acc);
#ifdef __linux__
  /* Without /proc nothing can be verified, so nothing is reported. */
  FILE *maps = fopen("/proc/self/maps", "r");
#endif
  for (size_t i = 0; i < acc.len; i++) {
#ifdef __linux__
    char *path = maps != NULL ? mapped_file(maps, acc.items[i].load_addr) : NULL;
#else
    /* No /proc/self/maps: resolve the loader's name, unverified. */
    char *path = realpath(acc.items[i].name, NULL);
#endif
    if (path != NULL) {
      cons_string(&result, path);
      free(path);
    }
    free(acc.items[i].name);
  }
#ifdef __linux__
  if (maps != NULL) fclose(maps);
#endif
  free(acc.items);
  CAMLreturn(result);
}

#else /* Other Unix (e.g. macOS, where HIP is not available): no discovery. */

value hipjit_loaded_modules(value unit) {
  CAMLparam1(unit);
  CAMLreturn(Val_emptylist);
}

#endif

value hipjit_windows_display_drivers(value unit) {
  CAMLparam1(unit);
  CAMLreturn(Val_emptylist);
}

#endif /* _WIN32 */

#ifndef EIO_UNIX_STUBS_H
#define EIO_UNIX_STUBS_H

#include <errno.h>
#include <string.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>

/* A function to convert directory entry kinds into
 * Unix.file_kind options.
 */
CAMLprim value eio_unix_file_type_of_dtype(int d_type);

Caml_inline void caml_stat_free_preserving_errno(void *ptr) {
  int saved = errno;
  caml_stat_free(ptr);
  errno = saved;
}

/* Allocate both paths together so only *old_path needs freeing. */
Caml_inline void eio_copy_paths(value v_old, value v_new, char **old_path, char **new_path) {
  size_t old_len = caml_string_length(v_old) + 1;
  size_t new_len = caml_string_length(v_new) + 1;
  *old_path = caml_stat_alloc(old_len + new_len);
  *new_path = *old_path + old_len;
  memcpy(*old_path, String_val(v_old), old_len);
  memcpy(*new_path, String_val(v_new), new_len);
}

#endif

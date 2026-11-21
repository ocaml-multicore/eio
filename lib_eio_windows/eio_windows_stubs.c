#define _FILE_OFFSET_BITS 64

#include <sys/types.h>
#include <sys/stat.h>
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <stdlib.h>
#include <winsock2.h>
#include <windows.h>
#include <assert.h>
#include <ntstatus.h>
#include <bcrypt.h>
#include <winternl.h>
#include <ntdef.h>

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/unixsupport.h>
#include <caml/bigarray.h>
#include <caml/custom.h>
#include <caml/osdeps.h>

/* unixsupport.h uses plain extern; cross-DLL calls need indirect imports. */
CAMLextern value caml_win32_alloc_handle(HANDLE);
CAMLextern void caml_win32_maperr(DWORD);
CAMLextern void caml_unix_check_path(value, const char *);
CAMLnoret CAMLextern void caml_unix_error(int, const char *, value);
CAMLnoret CAMLextern void caml_uerror(const char *, value);

CAMLprim value caml_eio_windows_getrandom(value v_ba, value v_off, value v_len)
{
  CAMLparam1(v_ba);
  ssize_t ret;
  ssize_t off = (ssize_t)Long_val(v_off);
  ssize_t len = (ssize_t)Long_val(v_len);
  do
  {
    void *buf = (uint8_t *)Caml_ba_data_val(v_ba) + off;
    caml_enter_blocking_section();
    ret = BCryptGenRandom(NULL, buf, len, BCRYPT_USE_SYSTEM_PREFERRED_RNG);
    caml_leave_blocking_section();
  } while (errno == EINTR);
  if (ret != STATUS_SUCCESS)
    uerror("getrandom", Nothing);
  CAMLreturn(Val_long(len));
}

// File-system operations

static UNICODE_STRING nt_path(value path, const char *op)
{
  UNICODE_STRING name;
  caml_unix_check_path(path, op);
  wchar_t *buf = caml_stat_strdup_to_utf16(String_val(path));
  RtlInitUnicodeString(&name, buf);
  /* RtlInitUnicodeString silently truncates names that do not fit. */
  if (buf[name.Length / sizeof(wchar_t)] != L'\0') {
    caml_stat_free(buf);
    caml_unix_error(ENAMETOOLONG, op, path);
  }
  return name;
}

CAMLprim value caml_eio_windows_openat(value v_dirfd, value v_beneath, value v_open_link, value v_pathname, value v_desired_access, value v_create_disposition, value v_create_options)
{
  CAMLparam2(v_dirfd, v_pathname);
  CAMLlocal1(result);
  HANDLE h, dir;
  OBJECT_ATTRIBUTES obj_attr;
  IO_STATUS_BLOCK io_status;
  NTSTATUS r;

  result = caml_win32_alloc_handle(INVALID_HANDLE_VALUE);
  UNICODE_STRING relative = nt_path(v_pathname, "openat");

  dir = Is_some(v_dirfd) ? Handle_val(Some_val(v_dirfd)) : NULL;

  InitializeObjectAttributes(
    &obj_attr,
    &relative,
    OBJ_CASE_INSENSITIVE | (Bool_val(v_beneath) ? OBJ_DONT_REPARSE : 0),
    dir,
    NULL
  );

  /* Keep parent handles opened for directory operations pinned during lookup. */
  ULONG share = FILE_SHARE_READ | FILE_SHARE_WRITE;
  if (Int_val(v_create_options) & FILE_NON_DIRECTORY_FILE) share |= FILE_SHARE_DELETE;
  ACCESS_MASK access = Int_val(v_desired_access) | FILE_READ_ATTRIBUTES;
  ULONG disposition = Int_val(v_create_disposition);
  ULONG options = FILE_SYNCHRONOUS_IO_NONALERT | FILE_OPEN_FOR_BACKUP_INTENT
    | Int_val(v_create_options) | (Bool_val(v_open_link) ? FILE_OPEN_REPARSE_POINT : 0);

  caml_enter_blocking_section_no_pending();
  r = NtCreateFile(&h, access, &obj_attr, &io_status, NULL, FILE_ATTRIBUTE_NORMAL,
                   share, disposition, options, NULL, 0);
  caml_leave_blocking_section();
  caml_stat_free(relative.Buffer);

  if (!NT_SUCCESS(r)) {
    DWORD err = RtlNtStatusToDosError(r);
    if (err == ERROR_REPARSE_POINT_ENCOUNTERED)
      caml_unix_error(-WSAELOOP, "openat", v_pathname);
    caml_win32_maperr(err);
    uerror("openat", v_pathname);
  }

  Handle_val(result) = h;
  CAMLreturn(result);
}

value caml_eio_windows_openat_bytes(value* values, int argc) {
    return caml_eio_windows_openat(values[0], values[1], values[2], values[3], values[4], values[5], values[6]);
}

CAMLprim value caml_eio_windows_reparse_point(value v_fd)
{
  CAMLparam1(v_fd);
  CAMLlocal2(target, result);
  HANDLE h = Handle_val(v_fd);
  BY_HANDLE_FILE_INFORMATION info;
  union {
    REPARSE_DATA_BUFFER point;
    char bytes[MAXIMUM_REPARSE_DATA_BUFFER_SIZE + sizeof(wchar_t)];
  } buffer;
  DWORD len;
  size_t header, offset, length;
  BOOL relative = FALSE;

  if (!GetFileInformationByHandle(h, &info) || !(info.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT))
    CAMLreturn(Val_none);

  if (!DeviceIoControl(h, FSCTL_GET_REPARSE_POINT, NULL, 0, buffer.bytes,
                       MAXIMUM_REPARSE_DATA_BUFFER_SIZE, &len, NULL)) {
    caml_win32_maperr(GetLastError());
    uerror("readlink", Nothing);
  }
  if (len < FIELD_OFFSET(REPARSE_DATA_BUFFER, GenericReparseBuffer.DataBuffer))
    caml_unix_error(EINVAL, "readlink", Nothing);

  switch (buffer.point.ReparseTag) {
  case IO_REPARSE_TAG_SYMLINK:
    header = FIELD_OFFSET(REPARSE_DATA_BUFFER, SymbolicLinkReparseBuffer.PathBuffer);
    if (len < header) caml_unix_error(EINVAL, "readlink", Nothing);
    offset = buffer.point.SymbolicLinkReparseBuffer.SubstituteNameOffset;
    length = buffer.point.SymbolicLinkReparseBuffer.SubstituteNameLength;
    relative = (buffer.point.SymbolicLinkReparseBuffer.Flags & SYMLINK_FLAG_RELATIVE) != 0;
    break;
  case IO_REPARSE_TAG_MOUNT_POINT:
    header = FIELD_OFFSET(REPARSE_DATA_BUFFER, MountPointReparseBuffer.PathBuffer);
    if (len < header) caml_unix_error(EINVAL, "readlink", Nothing);
    offset = buffer.point.MountPointReparseBuffer.SubstituteNameOffset;
    length = buffer.point.MountPointReparseBuffer.SubstituteNameLength;
    break;
  default:
    CAMLreturn(Val_none);
  }
  if (offset % sizeof(wchar_t) || length % sizeof(wchar_t) || header + offset + length > len)
    caml_unix_error(EINVAL, "readlink", Nothing);
  /* The counted name need not be terminated; the buffer has one spare WCHAR. */
  wchar_t *name = (wchar_t *)(buffer.bytes + header + offset);
  name[length / sizeof(wchar_t)] = 0;
  target = caml_copy_string_of_utf16(name);
  result = caml_alloc_small(3, 0);
  Field(result, 0) = target;
  Field(result, 1) = Val_bool(relative);
  Field(result, 2) = Val_long(length);
  CAMLreturn(caml_alloc_some(result));
}

/* GetFullPathNameW is lexical: the target need not exist and no links are followed. */
CAMLprim value caml_eio_windows_full_path(value v_path)
{
  CAMLparam1(v_path);
  wchar_t path[UNICODE_STRING_MAX_CHARS + 1];
  caml_unix_check_path(v_path, "full_path");
  wchar_t *input = caml_stat_strdup_to_utf16(String_val(v_path));
  DWORD len = GetFullPathNameW(input, ARRAYSIZE(path), path, NULL);
  DWORD err = GetLastError();
  caml_stat_free(input);
  if (len == 0) {
    caml_win32_maperr(err);
    uerror("full_path", v_path);
  }
  if (len >= ARRAYSIZE(path)) caml_unix_error(ENAMETOOLONG, "full_path", v_path);
  CAMLreturn(caml_copy_string_of_utf16(path));
}

CAMLprim value caml_eio_windows_realpath_fd(value v_fd)
{
  CAMLparam1(v_fd);
  wchar_t path[UNICODE_STRING_MAX_CHARS + 1];
  HANDLE h = Handle_val(v_fd);
  DWORD len, err;
  caml_enter_blocking_section();
  len = GetFinalPathNameByHandleW(h, path, ARRAYSIZE(path), FILE_NAME_NORMALIZED | VOLUME_NAME_DOS);
  err = GetLastError();
  caml_leave_blocking_section();
  if (len == 0) {
    caml_win32_maperr(err);
    uerror("realpath", Nothing);
  }
  if (len >= ARRAYSIZE(path)) caml_unix_error(ENAMETOOLONG, "realpath", Nothing);
  CAMLreturn(caml_copy_string_of_utf16(path));
}

CAMLprim value caml_eio_windows_readdir_batch(value v_fd, value v_restart)
{
  CAMLparam2(v_fd, v_restart);
  CAMLlocal3(result, name, cell);
  HANDLE h = Handle_val(v_fd);
  union {
    FILE_ID_BOTH_DIR_INFO align;
    char bytes[65536 + sizeof(wchar_t)];
  } buffer;
  FILE_INFO_BY_HANDLE_CLASS cls = Bool_val(v_restart) ? FileIdBothDirectoryRestartInfo : FileIdBothDirectoryInfo;
  caml_enter_blocking_section();
  BOOL ok = GetFileInformationByHandleEx(h, cls, buffer.bytes, 65536);
  DWORD err = GetLastError();
  caml_leave_blocking_section();
  if (!ok) {
    if (err == ERROR_NO_MORE_FILES || (Bool_val(v_restart) && err == ERROR_FILE_NOT_FOUND))
      CAMLreturn(Val_emptylist);
    caml_win32_maperr(err);
    uerror("readdir", Nothing);
  }
  result = Val_emptylist;
  FILE_ID_BOTH_DIR_INFO *entry = (FILE_ID_BOTH_DIR_INFO *)buffer.bytes;
  for (;;) {
    DWORD next = entry->NextEntryOffset;
    size_t len = entry->FileNameLength / sizeof(wchar_t);
    /* Leave room for a terminator even when the last name fills the buffer. */
    wchar_t saved = next ? entry->FileName[len] : 0;
    entry->FileName[len] = 0;
    name = caml_copy_string_of_utf16(entry->FileName);
    entry->FileName[len] = saved;
    cell = caml_alloc_small(2, 0);
    Field(cell, 0) = name;
    Field(cell, 1) = result;
    result = cell;
    if (next == 0) break;
    entry = (FILE_ID_BOTH_DIR_INFO *)((char *)entry + next);
  }
  CAMLreturn(result);
}

/* Privilege acquisition is thread-local; Developer Mode may allow creation without it. */
typedef NTSTATUS (NTAPI *pRtlAcquirePrivilege)(PULONG, ULONG, ULONG, PVOID *);
typedef VOID (NTAPI *pRtlReleasePrivilege)(PVOID);

CAMLprim value caml_eio_windows_symlinkat(value v_dir, value v_path, value v_to_dir, value v_data)
{
  CAMLparam4(v_dir, v_path, v_to_dir, v_data);
  union {
    REPARSE_DATA_BUFFER point;
    char bytes[MAXIMUM_REPARSE_DATA_BUFFER_SIZE];
  } buffer;
  size_t header = FIELD_OFFSET(REPARSE_DATA_BUFFER, SymbolicLinkReparseBuffer.PathBuffer);
  caml_unix_check_path(Field(v_data, 0), "symlink");
  caml_unix_check_path(Field(v_data, 1), "symlink");
  wchar_t *target = caml_stat_strdup_to_utf16(String_val(Field(v_data, 0)));
  wchar_t *print = caml_stat_strdup_to_utf16(String_val(Field(v_data, 1)));
  size_t target_len = wcslen(target) * sizeof(wchar_t);
  size_t print_len = wcslen(print) * sizeof(wchar_t);
  size_t size = header + target_len + print_len;
  if (size > sizeof(buffer.bytes)) {
    caml_stat_free(target);
    caml_stat_free(print);
    caml_unix_error(ENAMETOOLONG, "symlink", v_path);
  }
  memset(&buffer, 0, header);
  buffer.point.ReparseTag = IO_REPARSE_TAG_SYMLINK;
  buffer.point.ReparseDataLength = (USHORT)(size - FIELD_OFFSET(REPARSE_DATA_BUFFER, GenericReparseBuffer.DataBuffer));
  buffer.point.SymbolicLinkReparseBuffer.SubstituteNameLength = (USHORT)target_len;
  buffer.point.SymbolicLinkReparseBuffer.PrintNameOffset = (USHORT)target_len;
  buffer.point.SymbolicLinkReparseBuffer.PrintNameLength = (USHORT)print_len;
  buffer.point.SymbolicLinkReparseBuffer.Flags = Bool_val(Field(v_data, 2)) ? SYMLINK_FLAG_RELATIVE : 0;
  memcpy(buffer.bytes + header, target, target_len);
  memcpy(buffer.bytes + header + target_len, print, print_len);
  caml_stat_free(target);
  caml_stat_free(print);
  HANDLE dir = Handle_val(v_dir), h;
  OBJECT_ATTRIBUTES attr;
  IO_STATUS_BLOCK io;
  DWORD err = 0, returned;
  NTSTATUS status;
  PVOID privilege_state = NULL;
  ULONG privilege = 35;  /* SE_CREATE_SYMBOLIC_LINK_PRIVILEGE */
  HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
  pRtlAcquirePrivilege acquire = (pRtlAcquirePrivilege)GetProcAddress(ntdll, "RtlAcquirePrivilege");
  pRtlReleasePrivilege release = (pRtlReleasePrivilege)GetProcAddress(ntdll, "RtlReleasePrivilege");
  UNICODE_STRING name = nt_path(v_path, "symlink");
  InitializeObjectAttributes(&attr, &name, OBJ_CASE_INSENSITIVE, dir, NULL);
  ULONG options = FILE_OPEN_REPARSE_POINT | FILE_SYNCHRONOUS_IO_NONALERT |
    (Bool_val(v_to_dir) ? FILE_DIRECTORY_FILE : FILE_NON_DIRECTORY_FILE);
  caml_enter_blocking_section_no_pending();
  if (acquire && release) acquire(&privilege, 1, 0, &privilege_state);
  status = NtCreateFile(&h, SYNCHRONIZE | FILE_WRITE_ATTRIBUTES | DELETE, &attr, &io,
                  NULL, FILE_ATTRIBUTE_NORMAL, 0, FILE_CREATE, options, NULL, 0);
  if (!NT_SUCCESS(status)) err = RtlNtStatusToDosError(status);
  else {
    if (!DeviceIoControl(h, FSCTL_SET_REPARSE_POINT, buffer.bytes, (DWORD)size, NULL, 0, &returned, NULL)) {
      err = GetLastError();
      /* Roll back the object we created, using its handle rather than its name. */
      FILE_DISPOSITION_INFO disposition = { TRUE };
      SetFileInformationByHandle(h, FileDispositionInfo, &disposition, sizeof(disposition));
    }
    CloseHandle(h);
  }
  if (privilege_state) release(privilege_state);
  caml_leave_blocking_section();
  caml_stat_free(name.Buffer);
  if (err) {
    caml_win32_maperr(err);
    uerror("symlink", v_path);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value caml_eio_windows_unlinkat(value v_dirfd, value v_pathname, value v_dir)
{
  CAMLparam3(v_dirfd, v_pathname, v_dir);
  HANDLE h, dir;
  OBJECT_ATTRIBUTES obj_attr;
  IO_STATUS_BLOCK io_status;
  NTSTATUS r;

  UNICODE_STRING relative = nt_path(v_pathname, "unlinkat");

  dir = Is_some(v_dirfd) ? Handle_val(Some_val(v_dirfd)) : NULL;

  InitializeObjectAttributes(
    &obj_attr,
    &relative,
    OBJ_CASE_INSENSITIVE,
    dir,
    NULL
  );

  /* Ordinary files and rmdir need only DELETE access. Only directory links
     need an attribute query, to distinguish them from ordinary directories. */
  BOOL is_dir = Bool_val(v_dir);
  BOOL check_link = FALSE;
  DWORD err = 0;
  caml_enter_blocking_section_no_pending();
retry_open:
  r = NtCreateFile(
    &h,
    (SYNCHRONIZE | DELETE | (check_link ? FILE_READ_ATTRIBUTES : 0)),
    &obj_attr,
    &io_status,
    0, // Allocation size
    FILE_ATTRIBUTE_NORMAL, // TODO: Could check flags to see if we can do READONLY here a la OCaml
    FILE_SHARE_READ | FILE_SHARE_DELETE | (check_link ? 0 : FILE_SHARE_WRITE),
    FILE_OPEN,
    (((is_dir || check_link) ? FILE_DIRECTORY_FILE : FILE_NON_DIRECTORY_FILE) | FILE_SYNCHRONOUS_IO_NONALERT
     | FILE_OPEN_REPARSE_POINT),
    NULL, // Extended attribute buffer
    0     // Extended attribute buffer length
  );

  if (r == STATUS_FILE_IS_A_DIRECTORY && !is_dir && !check_link) {
    check_link = TRUE;
    goto retry_open;
  }

  if (!NT_SUCCESS(r)) {
    err = RtlNtStatusToDosError(r);
    goto done;
  }

  /* Check and delete the same handle to prevent replacement between operations. */
  if (check_link) {
    FILE_ATTRIBUTE_TAG_INFO info;
    if (!GetFileInformationByHandleEx(h, FileAttributeTagInfo, &info, sizeof(info)))
      err = GetLastError();
    else if (!(info.FileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) ||
             (info.ReparseTag != IO_REPARSE_TAG_SYMLINK && info.ReparseTag != IO_REPARSE_TAG_MOUNT_POINT))
      err = ERROR_ACCESS_DENIED;
  }
  if (!err) {
    FILE_DISPOSITION_INFO_EX disposition = { FILE_DISPOSITION_FLAG_DELETE | FILE_DISPOSITION_FLAG_POSIX_SEMANTICS };
    if (!SetFileInformationByHandle(h, FileDispositionInfoEx, &disposition, sizeof(disposition))) {
      err = GetLastError();
      if (err == ERROR_INVALID_PARAMETER || err == ERROR_NOT_SUPPORTED || err == ERROR_INVALID_FUNCTION) {
        FILE_DISPOSITION_INFO legacy = { TRUE };
        err = SetFileInformationByHandle(h, FileDispositionInfo, &legacy, sizeof(legacy)) ? 0 : GetLastError();
      }
    }
  }
  CloseHandle(h);
done:
  caml_leave_blocking_section();
  caml_stat_free(relative.Buffer);
  if (err) {
    caml_win32_maperr(err);
    uerror("unlinkat", v_pathname);
  }

  CAMLreturn(Val_unit);
}

/* Missing from mingw's winternl.h but fixed by Windows kernel ABI */
#define FileRenameInformationEx ((FILE_INFORMATION_CLASS)65)

CAMLprim value caml_eio_windows_renameat(value v_old_fd, value v_old_path, value v_new_fd, value v_new_path)
{
  CAMLparam4(v_old_fd, v_old_path, v_new_fd, v_new_path);
  HANDLE h, old_dir, new_dir;
  OBJECT_ATTRIBUTES obj_attr;
  IO_STATUS_BLOCK io_status;
  wchar_t *new_path;
  union {
    FILE_RENAME_INFO info;
    char bytes[sizeof(FILE_RENAME_INFO) + UNICODE_STRING_MAX_BYTES];
  } buffer;
  FILE_RENAME_INFO *info = &buffer.info;
  size_t name_len, info_size;
  NTSTATUS r;

  caml_unix_check_path(v_new_path, "renameat");
  old_dir = Is_some(v_old_fd) ? Handle_val(Some_val(v_old_fd)) : NULL;
  new_dir = Is_some(v_new_fd) ? Handle_val(Some_val(v_new_fd)) : NULL;

  /* Finish all potentially raising conversions before opening the source. */
  new_path = caml_stat_strdup_to_utf16(String_val(v_new_path));
  name_len = wcslen(new_path) * sizeof(wchar_t);
  info_size = sizeof(FILE_RENAME_INFO) + name_len;
  if (info_size > sizeof(buffer.bytes)) {
    caml_stat_free(new_path);
    caml_unix_error(ENAMETOOLONG, "renameat", v_new_path);
  }
  info->Flags = FILE_RENAME_FLAG_REPLACE_IF_EXISTS | FILE_RENAME_FLAG_POSIX_SEMANTICS;
  info->RootDirectory = new_dir;
  info->FileNameLength = (ULONG)name_len;
  memcpy(info->FileName, new_path, name_len);
  caml_stat_free(new_path);

  UNICODE_STRING relative = nt_path(v_old_path, "renameat");
  InitializeObjectAttributes(&obj_attr, &relative, OBJ_CASE_INSENSITIVE, old_dir, NULL);
  caml_enter_blocking_section_no_pending();
  r = NtCreateFile(
    &h,
    DELETE | SYNCHRONIZE,
    &obj_attr,
    &io_status,
    0,
    FILE_ATTRIBUTE_NORMAL,
    (FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE),
    FILE_OPEN,
    (FILE_SYNCHRONOUS_IO_NONALERT | FILE_OPEN_FOR_BACKUP_INTENT | FILE_OPEN_REPARSE_POINT),
    NULL,
    0
  );
  BOOL opened = NT_SUCCESS(r);
  if (opened) {
    r = NtSetInformationFile(h, &io_status, info, (ULONG)info_size, FileRenameInformationEx);
    if (r == STATUS_INVALID_PARAMETER || r == STATUS_INVALID_INFO_CLASS) {
      /* FAT32 volumes only seem to have the original class afaict */
      info->Flags = 0;
      info->ReplaceIfExists = TRUE;
      r = NtSetInformationFile(h, &io_status, info, (ULONG)info_size, FileRenameInformation);
    }
    CloseHandle(h);
  }
  caml_leave_blocking_section();
  caml_stat_free(relative.Buffer);
  if (!NT_SUCCESS(r)) {
    caml_win32_maperr(RtlNtStatusToDosError(r));
    uerror("renameat", opened ? v_new_path : v_old_path);
  }

  CAMLreturn(Val_unit);
}

CAMLprim value caml_eio_windows_spawn(value v_cwd, value v_env,
                                      value v_stdin, value v_stdout, value v_stderr,
                                      value v_cmdline)
{
  CAMLparam5(v_cwd, v_env, v_stdin, v_stdout, v_stderr);
  CAMLxparam1(v_cmdline);
  CAMLlocal2(v_result, v_handle);

  wchar_t *cmdline = NULL, *cwd = NULL, *env_block = NULL;
  HANDLE src[3];
  HANDLE dup[3] = { NULL, NULL, NULL };
  STARTUPINFOEXW si;
  PROCESS_INFORMATION pi;
  SIZE_T attr_size = 0;
  BOOL ok = FALSE;
  DWORD err = 0;
  DWORD create_flags = EXTENDED_STARTUPINFO_PRESENT | CREATE_UNICODE_ENVIRONMENT;
  HANDLE cur = GetCurrentProcess();

  memset(&si, 0, sizeof(si));
  memset(&pi, 0, sizeof(pi));

  caml_unix_check_path(v_cmdline, "execve");
  if (Is_some(v_cwd)) caml_unix_check_path(Field(v_cwd, 0), "execve");
  v_handle = caml_win32_alloc_handle(INVALID_HANDLE_VALUE);
  v_result = caml_alloc_tuple(2);
  Store_field(v_result, 1, v_handle);
  cmdline = caml_stat_strdup_to_utf16(String_val(v_cmdline));
  /* CreateProcessW's limit includes the terminating UTF-16 NUL. */
  if (wcslen(cmdline) >= 32767) {
    caml_stat_free(cmdline);
    caml_unix_error(E2BIG, "execve", v_cmdline);
  }
  if (Is_some(v_cwd)) cwd = caml_stat_strdup_to_utf16(String_val(Field(v_cwd, 0)));
  env_block = caml_stat_char_array_to_utf16(String_val(v_env), caml_string_length(v_env), NULL);

  src[0] = Handle_val(v_stdin);
  src[1] = Handle_val(v_stdout);
  src[2] = Handle_val(v_stderr);

  for (int i = 0; i < 3; i++) {
    if (!DuplicateHandle(cur, src[i], cur, &dup[i], 0, TRUE, DUPLICATE_SAME_ACCESS)) {
      err = GetLastError();
      goto cleanup;
    }
  }

  si.StartupInfo.cb = sizeof(STARTUPINFOEXW);
  si.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
  si.StartupInfo.hStdInput  = dup[0];
  si.StartupInfo.hStdOutput = dup[1];
  si.StartupInfo.hStdError  = dup[2];

  if (!GetConsoleWindow()) create_flags |= CREATE_NO_WINDOW;

  InitializeProcThreadAttributeList(NULL, 1, 0, &attr_size);
  si.lpAttributeList = caml_stat_alloc_noexc(attr_size);
  if (si.lpAttributeList == NULL) {
    err = ERROR_NOT_ENOUGH_MEMORY;
    goto cleanup;
  }
  if (!InitializeProcThreadAttributeList(si.lpAttributeList, 1, 0, &attr_size)) {
    err = GetLastError();
    caml_stat_free(si.lpAttributeList);
    si.lpAttributeList = NULL;
    goto cleanup;
  }
  if (!UpdateProcThreadAttribute(si.lpAttributeList, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST,
                                 dup, 3 * sizeof(HANDLE), NULL, NULL)) {
    err = GetLastError();
    goto cleanup;
  }

  caml_enter_blocking_section_no_pending();
  ok = CreateProcessW(NULL, cmdline, NULL, NULL, TRUE, create_flags, env_block, cwd,
                      &si.StartupInfo, &pi);
  if (!ok) err = GetLastError();
  caml_leave_blocking_section();

cleanup:
  if (si.lpAttributeList) {
    DeleteProcThreadAttributeList(si.lpAttributeList);
    caml_stat_free(si.lpAttributeList);
  }
  for (int i = 0; i < 3; i++)
    if (dup[i]) CloseHandle(dup[i]);
  caml_stat_free(cmdline);
  caml_stat_free(cwd);
  caml_stat_free(env_block);

  if (!ok) {
    caml_win32_maperr(err);
    /* Named "execve" so the portable error translation applies unchanged. */
    uerror("execve", v_cmdline);
  }

  CloseHandle(pi.hThread);
  Handle_val(v_handle) = pi.hProcess;
  Store_field(v_result, 0, Val_long(pi.dwProcessId));
  CAMLreturn(v_result);
}

CAMLprim value caml_eio_windows_spawn_bytes(value *argv, int argn)
{
  (void)argn;
  return caml_eio_windows_spawn(argv[0], argv[1], argv[2], argv[3],
                                argv[4], argv[5]);
}

CAMLprim value caml_eio_windows_process_wait(value v_handle)
{
  CAMLparam1(v_handle);
  HANDLE h = Handle_val(v_handle);
  DWORD code = 0;
  DWORD wait_res;
  caml_enter_blocking_section();
  wait_res = WaitForSingleObject(h, INFINITE);
  caml_leave_blocking_section();
  if (wait_res == WAIT_FAILED) {
    caml_win32_maperr(GetLastError());
    uerror("process_wait", Nothing);
  }
  if (!GetExitCodeProcess(h, &code)) {
    caml_win32_maperr(GetLastError());
    uerror("process_wait", Nothing);
  }
  CAMLreturn(Val_long((intnat)(unsigned int)code));
}

CAMLprim value caml_eio_windows_process_terminate(value v_handle, value v_code)
{
  CAMLparam2(v_handle, v_code);
  /* Signalling an already-exited process is a no-op rather than an error. */
  CAMLreturn(Val_bool(TerminateProcess(Handle_val(v_handle), (UINT)Long_val(v_code))));
}

/* A write larger than the pipe quota can expose a prefix and then report only
   ERROR_BROKEN_PIPE if the reader closes. Submit at most one buffer at a time. */
CAMLprim value caml_eio_windows_pipe_write_size(value fd, value len)
{
  CAMLparam2(fd, len);
  HANDLE h = Handle_val(fd);
  if (Descr_kind_val(fd) == KIND_SOCKET || GetFileType(h) != FILE_TYPE_PIPE) CAMLreturn(len);
  DWORD flags, out_size, in_size, quota = 0;
  caml_enter_blocking_section();
  if (GetNamedPipeInfo(h, &flags, &out_size, &in_size, NULL))
    quota = (flags & PIPE_SERVER_END) ? out_size : in_size;
  caml_leave_blocking_section();
  if (!quota) quota = 1;
  CAMLreturn((uintnat)Long_val(len) > quota ? Val_long(quota) : len);
}

CAMLprim value caml_eio_windows_read_sync_pipe(value fd, value ba, value off, value len)
{
  CAMLparam4(fd, ba, off, len);
  HANDLE h = Handle_val(fd);
  void *buf = (char *)Caml_ba_data_val(ba) + Long_val(off);
  uintnat size = Long_val(len);
  DWORD n = 0;
  caml_enter_blocking_section();
  DWORD err = ReadFile(h, buf, size > MAXDWORD ? MAXDWORD : (DWORD)size, &n, NULL)
    ? ERROR_SUCCESS : GetLastError();
  caml_leave_blocking_section();
  if (err == ERROR_BROKEN_PIPE || err == ERROR_HANDLE_EOF) CAMLreturn(Val_int(-1));
  if (err != ERROR_SUCCESS && err != ERROR_MORE_DATA) {
    caml_win32_maperr(err);
    uerror("read", Nothing);
  }
  CAMLreturn(Val_long(n));
}

CAMLprim value caml_eio_windows_io_thread_id(value unit)
{
  return caml_copy_int32(GetCurrentThreadId());
}

CAMLprim value caml_eio_windows_cancel_sync_io(value id)
{
  HANDLE thread = OpenThread(THREAD_TERMINATE, FALSE, Int32_val(id));
  if (thread != NULL) {
    DWORD err = CancelSynchronousIo(thread) ? ERROR_SUCCESS : GetLastError();
    CloseHandle(thread);
    if (err == ERROR_SUCCESS) return Val_true;
    if (err == ERROR_NOT_FOUND) return Val_false;
    caml_win32_maperr(err);
  } else {
    caml_win32_maperr(GetLastError());
  }
  uerror("CancelSynchronousIo", Nothing);
}

/* Constructor order of File_io.kind. */
enum fd_kind { FD_POLLABLE, FD_SOCKET, FD_PIPE, FD_FILE, FD_APPEND_FILE, FD_SYNC, FD_SYNC_PIPE };

CAMLprim value caml_eio_windows_is_socket(value fd)
{
  return Val_bool(Descr_kind_val(fd) == KIND_SOCKET);
}

CAMLprim value caml_eio_windows_is_pipe(value fd)
{
  return Val_bool(Descr_kind_val(fd) != KIND_SOCKET && GetFileType(Handle_val(fd)) == FILE_TYPE_PIPE);
}

#ifndef FILE_PIPE_CONNECTED_STATE
#define FILE_PIPE_CONNECTED_STATE 3
#endif

/* A synchronous query can wait behind foreign I/O before Windows can cancel
   it. Keep a single native observation per file object, independent of the
   lifetime of the OCaml domains waiting for it. */
struct pipe_probe {
  struct pipe_probe *next;
  HANDLE file;
  BOOL write, started, ready;
  DWORD error;
  LONG refs, done;
};

struct pipe_wait {
  struct pipe_probe *probe;
  BOOL retry;
};

static SRWLOCK pipe_probes_lock = SRWLOCK_INIT;
static struct pipe_probe *pipe_probes;
static BOOL (WINAPI *same_pipe_object)(HANDLE, HANDLE);

static void drop_pipe_probe(struct pipe_probe *p)
{
  if (InterlockedDecrement(&p->refs) == 0) free(p);
}

/* Inherited sockets are tagged as handles by the runtime and report FILE_TYPE_PIPE. */
static BOOL is_socket_handle(HANDLE h)
{
  int type, size = sizeof(type);
  return getsockopt((SOCKET)h, SOL_SOCKET, SO_TYPE, (char *)&type, &size) == 0;
}

/* FSCTL_PIPE_PEEK returns the four fixed fields of FILE_PIPE_PEEK_BUFFER
   even when the payload does not fit. PeekNamedPipe omits the message count. */
#ifndef FSCTL_PIPE_PEEK
#define FSCTL_PIPE_PEEK CTL_CODE(FILE_DEVICE_NAMED_PIPE, 3, METHOD_BUFFERED, FILE_READ_DATA)
#endif

static void peek_pipe(struct pipe_probe *p)
{
  struct { ULONG state, bytes, messages, first_message_length; } info = {0};
  HANDLE event = CreateEventW(NULL, TRUE, FALSE, NULL);
  if (!event) {
    p->error = GetLastError();
    return;
  }
  /* A borrowed overlapped handle may already have a completion port. */
  IO_STATUS_BLOCK io;
  HANDLE tagged = (HANDLE)((ULONG_PTR)event | 1);
  NTSTATUS status = NtFsControlFile(p->file, tagged, NULL, NULL, &io, FSCTL_PIPE_PEEK,
                                    NULL, 0, &info, sizeof(info));
  if (status == STATUS_PENDING) {
    WaitForSingleObject(event, INFINITE);
    status = io.Status;
  }
  CloseHandle(event);
  if (NT_SUCCESS(status) || status == STATUS_BUFFER_OVERFLOW)
    p->ready = info.bytes != 0 || info.messages != 0 || info.state != FILE_PIPE_CONNECTED_STATE;
  else p->error = RtlNtStatusToDosError(status);
}

static BOOL pipe_closed(DWORD error)
{
  return error == ERROR_BROKEN_PIPE || error == ERROR_NO_DATA || error == ERROR_PIPE_NOT_CONNECTED;
}

static VOID CALLBACK observe_pipe(PTP_CALLBACK_INSTANCE instance, void *arg)
{
  struct pipe_probe *p = arg;
  CallbackMayRunLong(instance);
  AcquireSRWLockExclusive(&pipe_probes_lock);
  p->started = TRUE;
  ReleaseSRWLockExclusive(&pipe_probes_lock);
  if (InterlockedCompareExchange(&p->refs, 0, 0) > 1) {
    if (p->write) {
      IO_STATUS_BLOCK io;
      FILE_PIPE_LOCAL_INFORMATION info;
      NTSTATUS s = NtQueryInformationFile(p->file, &io, &info, sizeof(info), FilePipeLocalInformation);
      if (!NT_SUCCESS(s)) p->error = RtlNtStatusToDosError(s);
      else p->ready = info.NamedPipeState != FILE_PIPE_CONNECTED_STATE || info.WriteQuotaAvailable;
    } else {
      peek_pipe(p);
    }
    /* Winsock can serialize handle classification behind an unrelated pipe
       operation. Only consult it after the pipe query rejects the handle. */
    if (p->error && !pipe_closed(p->error) && is_socket_handle(p->file)) {
      WSAPOLLFD pollfd = {.fd = (SOCKET)p->file, .events = p->write ? POLLWRNORM : POLLRDNORM};
      int n = WSAPoll(&pollfd, 1, 0);
      p->error = n == SOCKET_ERROR ? WSAGetLastError() : ERROR_SUCCESS;
      p->ready = n > 0;
    } else if (p->write && !p->error && !p->ready) {
      p->error = ERROR_NOT_SUPPORTED;  /* A pending peer read can also exhaust the quota. */
    }
  }
  AcquireSRWLockExclusive(&pipe_probes_lock);
  struct pipe_probe **pos = &pipe_probes;
  while (*pos != p) pos = &(*pos)->next;
  *pos = p->next;
  ReleaseSRWLockExclusive(&pipe_probes_lock);
  CloseHandle(p->file);
  InterlockedExchange(&p->done, 1);
  drop_pipe_probe(p);
}

static void finalize_pipe_wait(value v)
{
  struct pipe_wait *w = Data_custom_val(v);
  if (w->probe) {
    drop_pipe_probe(w->probe);
    w->probe = NULL;
  }
}

static struct custom_operations pipe_wait_ops = {
  .identifier = "eio.windows.pipe_wait",
  .finalize = finalize_pipe_wait
};

CAMLprim value caml_eio_windows_release_pipe_probe(value v)
{
  finalize_pipe_wait(v);
  return Val_unit;
}

CAMLprim value caml_eio_windows_start_pipe_probe(value fd, value write)
{
  CAMLparam2(fd, write);
  CAMLlocal1(v);
  v = caml_alloc_custom(&pipe_wait_ops, sizeof(struct pipe_wait), 0, 1);
  struct pipe_wait *w = Data_custom_val(v);
  w->probe = NULL;
  HANDLE file = Handle_val(fd);
  AcquireSRWLockExclusive(&pipe_probes_lock);
  if (!same_pipe_object) {
    same_pipe_object = (BOOL (WINAPI *)(HANDLE, HANDLE))GetProcAddress(
        GetModuleHandleW(L"kernelbase.dll"), "CompareObjectHandles");
    if (!same_pipe_object) {
      ReleaseSRWLockExclusive(&pipe_probes_lock);
      caml_failwith("CompareObjectHandles is unavailable");
    }
  }
  for (struct pipe_probe *p = pipe_probes; p != NULL; p = p->next) {
    if (same_pipe_object(file, p->file)) {
      InterlockedIncrement(&p->refs);
      w->probe = p;
      w->retry = p->started || p->write != Bool_val(write);
      ReleaseSRWLockExclusive(&pipe_probes_lock);
      CAMLreturn(v);
    }
  }
  struct pipe_probe *p = calloc(1, sizeof(*p));
  if (!p) {
    ReleaseSRWLockExclusive(&pipe_probes_lock);
    caml_raise_out_of_memory();
  }
  p->write = Bool_val(write);
  p->refs = 2;
  if (DuplicateHandle(GetCurrentProcess(), file, GetCurrentProcess(), &p->file, 0, FALSE, DUPLICATE_SAME_ACCESS)
      && TrySubmitThreadpoolCallback(observe_pipe, p, NULL)) {
    p->next = pipe_probes;
    pipe_probes = p;
    w->probe = p;
    w->retry = FALSE;
    ReleaseSRWLockExclusive(&pipe_probes_lock);
    CAMLreturn(v);
  }
  DWORD error = GetLastError();
  ReleaseSRWLockExclusive(&pipe_probes_lock);
  if (p->file) CloseHandle(p->file);
  free(p);
  caml_win32_maperr(error);
  uerror("await_pipe", Nothing);
}

CAMLprim value caml_eio_windows_pipe_probe_result(value v)
{
  struct pipe_wait *w = Data_custom_val(v);
  struct pipe_probe *p = w->probe;
  if (!InterlockedCompareExchange(&p->done, 0, 0)) return Val_int(-1);
  /* Waiters arriving after sampling began must make a fresh observation. */
  if (w->retry) return Val_int(0);
  if (pipe_closed(p->error))
    return Val_true;
  if (p->error != ERROR_SUCCESS) {
    const char *op = p->write ? "await_writable" : "await_readable";
    if (p->error == ERROR_NOT_SUPPORTED) caml_unix_error(-WSAEOPNOTSUPP, op, Nothing);
    caml_win32_maperr(p->error);
    uerror(op, Nothing);
  }
  return Val_bool(p->ready);
}

static int is_overlapped(HANDLE h)
{
  IO_STATUS_BLOCK io;
  struct { ULONG Mode; } info;
  NTSTATUS status = NtQueryInformationFile(h, &io, &info, sizeof(info), FileModeInformation);
  return NT_SUCCESS(status) && !(info.Mode & (FILE_SYNCHRONOUS_IO_ALERT | FILE_SYNCHRONOUS_IO_NONALERT));
}

CAMLprim value caml_eio_windows_pipe_kind(value v_fd)
{
  CAMLparam1(v_fd);
  HANDLE h = Handle_val(v_fd);
  caml_enter_blocking_section();
  int kind = is_socket_handle(h) ? FD_SOCKET : is_overlapped(h) ? FD_PIPE : FD_SYNC_PIPE;
  caml_leave_blocking_section();
  CAMLreturn(Val_int(kind));
}

CAMLprim value caml_eio_windows_fd_kind(value v_fd)
{
  if (Descr_kind_val(v_fd) == KIND_SOCKET)
    return Val_int(FD_SOCKET);
  HANDLE h = Handle_val(v_fd);
  DWORD type = GetFileType(h);
  if (type == FILE_TYPE_CHAR) {
    DWORD mode;
    return Val_int(GetConsoleMode(h, &mode) ? FD_POLLABLE : FD_SYNC);
  }
  if (type == FILE_TYPE_PIPE)
    return Val_int(FD_PIPE);
  if (type != FILE_TYPE_DISK || !is_overlapped(h))
    return Val_int(FD_SYNC);
  IO_STATUS_BLOCK io;
  struct { ACCESS_MASK AccessFlags; } access;
  NTSTATUS status = NtQueryInformationFile(h, &io, &access, sizeof(access), FileAccessInformation);
  if (NT_SUCCESS(status) && (access.AccessFlags & FILE_APPEND_DATA) && !(access.AccessFlags & FILE_WRITE_DATA))
    return Val_int(FD_APPEND_FILE);
  return Val_int(FD_FILE);
}

CAMLprim value caml_eio_windows_seek(value v_fd, value v_offset, value v_whence)
{
  CAMLparam3(v_fd, v_offset, v_whence);
  LARGE_INTEGER offset, result;
  offset.QuadPart = Int64_val(v_offset);
  if (!SetFilePointerEx(Handle_val(v_fd), offset, &result, Int_val(v_whence))) {
    caml_win32_maperr(GetLastError());
    uerror("lseek", Nothing);
  }
  CAMLreturn(caml_copy_int64(result.QuadPart));
}

/* Constructor order of File_io.reopen_mode. */
enum reopen_mode { REOPEN_READ, REOPEN_WRITE, REOPEN_APPEND };

CAMLprim value caml_eio_windows_reopen(value v_fd, value v_mode)
{
  CAMLparam2(v_fd, v_mode);
  CAMLlocal1(result);
  IO_STATUS_BLOCK io;
  struct { ACCESS_MASK AccessFlags; } access;
  struct { ULONG Mode; } mode;
  HANDLE original = Handle_val(v_fd);
  NTSTATUS status = NtQueryInformationFile(original, &io, &access, sizeof(access), FileAccessInformation);
  if (!NT_SUCCESS(status)) {
    caml_win32_maperr(RtlNtStatusToDosError(status));
    uerror("FileAccessInformation", Nothing);
  }
  /* Reopening must not grant authority absent from the original handle. */
  enum reopen_mode request = Int_val(v_mode);
  DWORD rights = request == REOPEN_READ ? FILE_READ_DATA : FILE_APPEND_DATA;
  if (request == REOPEN_WRITE && (access.AccessFlags & FILE_WRITE_DATA)) rights = FILE_WRITE_DATA;
  if (!(access.AccessFlags & rights))
    caml_unix_error(EBADF, "ReOpenFile", Nothing);
  status = NtQueryInformationFile(original, &io, &mode, sizeof(mode), FileModeInformation);
  if (!NT_SUCCESS(status)) {
    caml_win32_maperr(RtlNtStatusToDosError(status));
    uerror("FileModeInformation", Nothing);
  }
  DWORD flags = FILE_FLAG_OPEN_REPARSE_POINT;
  if (request != REOPEN_APPEND) flags |= FILE_FLAG_OVERLAPPED;
  if (mode.Mode & FILE_WRITE_THROUGH) flags |= FILE_FLAG_WRITE_THROUGH;
  if (mode.Mode & FILE_NO_INTERMEDIATE_BUFFERING) flags |= FILE_FLAG_NO_BUFFERING;
  if (mode.Mode & FILE_SEQUENTIAL_ONLY) flags |= FILE_FLAG_SEQUENTIAL_SCAN;
  result = caml_win32_alloc_handle(INVALID_HANDLE_VALUE);
  caml_enter_blocking_section();
  HANDLE h = ReOpenFile(original, rights,
      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, flags);
  DWORD err = GetLastError();
  caml_leave_blocking_section();
  if (h == INVALID_HANDLE_VALUE) {
    if (err == ERROR_SHARING_VIOLATION) CAMLreturn(v_fd);
    caml_win32_maperr(err);
    uerror("ReOpenFile", Nothing);
  }
  Handle_val(result) = h;
  CAMLreturn(result);
}

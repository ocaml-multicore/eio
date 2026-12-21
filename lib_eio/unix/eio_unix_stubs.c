#include "primitives.h"

#include <unistd.h>
#include <fcntl.h>
#include <errno.h>
#include <dirent.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <string.h>
#ifdef __linux__
/* [makedev] and friends have lived here rather than in <sys/types.h>
   since glibc 2.28. See makedev(3). */
# include <sys/sysmacros.h>
#endif
#ifdef _WIN32
# include <winsock2.h>
# include <ws2tcpip.h>
# include <stdio.h>
#else
# include <sys/socket.h>
# include <sys/utsname.h>
# include <netdb.h>
# include <netinet/tcp.h>
#endif

#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/bigarray.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/unixsupport.h>

#include <caml/socketaddr.h>

#ifdef _WIN32
/* unixsupport.h includes wspiapi.h. Use the native Winsock DLL imports. */
#undef getaddrinfo
#undef freeaddrinfo
CAMLnoret CAMLextern
void caml_unix_error (int errcode, const char * cmdname, value arg);
CAMLnoret CAMLextern
void caml_uerror (const char * cmdname, value arg);
CAMLextern value caml_unix_alloc_inet_addr(struct in_addr *);
CAMLextern value caml_unix_alloc_inet6_addr(struct in6_addr *);
#endif

static void caml_stat_free_preserving_errno(void *ptr) {
  int saved = errno;
  caml_stat_free(ptr);
  errno = saved;
}

CAMLprim value eio_unix_uname(value v_unit) {
  CAMLparam0();
  CAMLlocal5(v_result, v_sysname, v_release, v_version, v_machine);
  #ifdef _WIN32
  typedef LONG (WINAPI *rtl_get_version)(RTL_OSVERSIONINFOW *);
  rtl_get_version get_version;
  RTL_OSVERSIONINFOW os = { sizeof(os) };
  SYSTEM_INFO si;
  const wchar_t *key = L"SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion";
  char release[32] = "", product[128] = "", display[64] = "", version[256];
  wchar_t buf[128];
  DWORD ubr = 0, size;
  const char *machine;
  /* GetVersionEx seems to report the version in the application manifest, so use ntdll instead */
  get_version = (rtl_get_version) GetProcAddress(GetModuleHandleW(L"ntdll.dll"), "RtlGetVersion");
  if (get_version && get_version(&os) == 0)
    snprintf(release, sizeof(release), "%lu.%lu.%lu", os.dwMajorVersion, os.dwMinorVersion, os.dwBuildNumber);
  GetNativeSystemInfo(&si);
  switch (si.wProcessorArchitecture) {
    case PROCESSOR_ARCHITECTURE_AMD64: machine = "x86_64"; break;
    case PROCESSOR_ARCHITECTURE_ARM64: machine = "arm64"; break;
    case PROCESSOR_ARCHITECTURE_INTEL: machine = "i386"; break;
    case PROCESSOR_ARCHITECTURE_ARM: machine = "arm"; break;
    default: machine = "";
  }
  v_sysname = caml_copy_string("Windows");
  v_release = caml_copy_string(release);
  size = sizeof(buf);
  if (RegGetValueW(HKEY_LOCAL_MACHINE, key, L"ProductName", RRF_RT_REG_SZ, NULL, buf, &size) == ERROR_SUCCESS)
    WideCharToMultiByte(CP_UTF8, 0, buf, -1, product, sizeof(product), NULL, NULL);
  size = sizeof(buf);
  if (RegGetValueW(HKEY_LOCAL_MACHINE, key, L"DisplayVersion", RRF_RT_REG_SZ, NULL, buf, &size) == ERROR_SUCCESS)
    WideCharToMultiByte(CP_UTF8, 0, buf, -1, display, sizeof(display), NULL, NULL);
  size = sizeof(ubr);
  RegGetValueW(HKEY_LOCAL_MACHINE, key, L"UBR", RRF_RT_REG_DWORD, NULL, &ubr, &size);
  snprintf(version, sizeof(version), "%s%s%s (%lu.%lu)",
           product, display[0] ? " " : "", display, os.dwBuildNumber, ubr);
  v_version = caml_copy_string(version);
  v_machine = caml_copy_string(machine);
  #else
  struct utsname buf;
  int ret = uname(&buf);
  if (ret == -1) caml_uerror("uname", Nothing);
  v_sysname = caml_copy_string(buf.sysname);
  v_release = caml_copy_string(buf.release);
  v_version = caml_copy_string(buf.version);
  v_machine = caml_copy_string(buf.machine);
  #endif
  v_result = caml_alloc_tuple(4);
  Store_field(v_result, 0, v_sysname);
  Store_field(v_result, 1, v_release);
  Store_field(v_result, 2, v_version);
  Store_field(v_result, 3, v_machine);
  CAMLreturn(v_result);
}

CAMLprim value eio_unix_is_blocking(value v_fd) {
  #ifdef _WIN32
  // We should not call this function from Windows
  caml_unix_error(EOPNOTSUPP, "Unsupported blocking check on Windows", Nothing);
  #else
  int fd = Int_val(v_fd);
  int r = fcntl(fd, F_GETFL, 0);
  if (r == -1)
    caml_uerror("fcntl", Nothing);

  return Val_bool((r & O_NONBLOCK) == 0);
  #endif
}

CAMLprim value eio_unix_readlinkat(value v_fd, value v_path, value v_cs) {
  #ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "readlinkat not supported on Windows", v_path);
  #else
  CAMLparam2(v_path, v_cs);
  char *path;
  value v_ba = Field(v_cs, 0);
  value v_off = Field(v_cs, 1);
  value v_len = Field(v_cs, 2);
  char *buf = (char *)Caml_ba_data_val(v_ba) + Long_val(v_off);
  size_t buf_size = Long_val(v_len);
  int fd = Int_val(v_fd);
  int ret;
  caml_unix_check_path(v_path, "readlinkat");
  path = caml_stat_strdup(String_val(v_path));
  caml_enter_blocking_section();
  ret = readlinkat(fd, path, buf, buf_size);
  caml_leave_blocking_section();
  caml_stat_free_preserving_errno(path);
  if (ret == -1) caml_uerror("readlinkat", v_path);
  CAMLreturn(Val_int(ret));
  #endif
}

CAMLprim value eio_unix_file_type_of_dtype (int d_type) {
  #ifdef _WIN32
  return caml_hash_variant("Unknown");
  #else
  switch (d_type) {
    case DT_REG: return caml_hash_variant("Regular_file");
    case DT_DIR: return caml_hash_variant("Directory");
    case DT_CHR: return caml_hash_variant("Character_special");
    case DT_BLK: return caml_hash_variant("Block_device");
	case DT_LNK: return caml_hash_variant("Symbolic_link");
	case DT_FIFO: return caml_hash_variant("Fifo");
	case DT_SOCK: return caml_hash_variant("Socket");
	default:
      return caml_hash_variant("Unknown");
  }
  #endif
}

CAMLprim value eio_unix_fchmodat(value v_fd, value v_path, value v_mode, value v_flags) {
  #ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "fchmodat not supported on Windows", v_path);
  #else
  CAMLparam1(v_path);
  char *path;
  int ret;
  caml_unix_check_path(v_path, "fchmodat");
  path = caml_stat_strdup(String_val(v_path));
  caml_enter_blocking_section();
  ret = fchmodat(Int_val(v_fd), path, Int_val(v_mode), Int_val(v_flags));
  caml_leave_blocking_section();
  caml_stat_free_preserving_errno(path);
  if (ret == -1) caml_uerror("fchmodat", v_path);
  CAMLreturn(Val_unit);
  #endif
}

CAMLprim value eio_unix_fchownat(value v_fd, value v_path, value v_uid, value v_gid, value v_flags) {
#ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "fchownat not supported on Windows", v_path);
#else
  CAMLparam3(v_path, v_uid, v_gid);
  char *path;
  int fd = Int_val(v_fd);
  uid_t uid = Int64_val(v_uid);
  gid_t gid = Int64_val(v_gid);
  int ret;
  caml_unix_check_path(v_path, "fchownat");
  path = caml_stat_strdup(String_val(v_path));
  caml_enter_blocking_section();
  ret = fchownat(fd, path, uid, gid, Int_val(v_flags));
  caml_leave_blocking_section();
  caml_stat_free_preserving_errno(path);
  if (ret == -1)
    caml_uerror("fchownat", v_path);
  CAMLreturn(Val_unit);
#endif
}

CAMLprim value eio_unix_makedev(value v_major, value v_minor) {
#ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "makedev not supported on Windows", Nothing);
#else
  return caml_copy_int64((int64_t) (dev_t) makedev(Long_val(v_major), Long_val(v_minor)));
#endif
}

CAMLprim value eio_unix_dev_major(value v_dev) {
#ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "major not supported on Windows", Nothing);
#else
  return Val_int(major((dev_t) Int64_val(v_dev)));
#endif
}

CAMLprim value eio_unix_dev_minor(value v_dev) {
#ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "minor not supported on Windows", Nothing);
#else
  return Val_int(minor((dev_t) Int64_val(v_dev)));
#endif
}

/* Keep in sync with [mknod] in private.ml. */
#ifndef _WIN32
static mode_t eio_unix_node_type(value v_kind) {
  switch (Int_val(v_kind)) {
    case 0: return S_IFIFO;
    case 1: return S_IFSOCK;
    case 2: return S_IFREG;
    case 3: return S_IFCHR;
    case 4: return S_IFBLK;
    default: caml_invalid_argument("mknodat: unknown node kind");
  }
}
#endif

CAMLprim value eio_unix_mknodat(value v_fd, value v_path, value v_kind, value v_perm, value v_dev) {
#ifdef _WIN32
  caml_unix_error(EOPNOTSUPP, "mknodat not supported on Windows", v_path);
#else
  CAMLparam1(v_path);
  int fd = Int_val(v_fd);
  char *path;
  mode_t mode = eio_unix_node_type(v_kind) | (Int_val(v_perm) & 07777);
  dev_t dev = (dev_t) Int64_val(v_dev);
  int ret;
  if ((int64_t) dev != Int64_val(v_dev)) caml_invalid_argument("mknodat: device number out of range");
  caml_unix_check_path(v_path, "mknodat");
  path = caml_stat_strdup(String_val(v_path));
  caml_enter_blocking_section_no_pending();
  ret = mknodat(fd, path, mode, dev);
  caml_leave_blocking_section();
  caml_stat_free_preserving_errno(path);
  if (ret == -1) caml_uerror("mknodat", v_path);
  CAMLreturn(Val_unit);
#endif
}

static int caml_eai_of_unix(int eai) {
  switch (eai) {
    // These numbers must match the order of constructors in Eio.Net.Getaddrinfo_error.t
#ifdef EAI_ADDRFAMILY
    case EAI_ADDRFAMILY: return 1;
#endif
    case EAI_AGAIN: return 2;
    case EAI_BADFLAGS: return 3;
#ifdef EAI_BADHINTS
    case EAI_BADHINTS: return 4;
#endif
    case EAI_FAIL: return 5;
    case EAI_FAMILY: return 6;
    case EAI_MEMORY: return 7;
#if defined(EAI_NODATA) && EAI_NODATA != EAI_NONAME
    case EAI_NODATA: return 8;
#endif
    case EAI_NONAME: return 9;
#ifdef EAI_OVERFLOW
    case EAI_OVERFLOW: return 10;
#endif
#ifdef EAI_PROTOCOL
    case EAI_PROTOCOL: return 11;
#endif
    case EAI_SERVICE: return 12;
    case EAI_SOCKTYPE: return 13;
    default: return 0;
  }
}

static value cons_addr(value tag, value addr, value list) {
  CAMLparam2(addr, list);
  CAMLlocal1(item);
  item = caml_alloc_2(0, tag, addr);
  CAMLreturn(caml_alloc_2(Tag_cons, item, list));
}

CAMLprim value eio_unix_getaddrinfo(value v_node, value v_service) {
  CAMLparam2(v_node, v_service);
  CAMLlocal4(v_result, v_list, v_host, v_addr);
  struct addrinfo *res = NULL;
  int r;
  int have_node = caml_string_length(v_node) > 0;
  int have_service = caml_string_length(v_service) > 0;

  {
    struct addrinfo hints = {
      .ai_family = AF_UNSPEC,
      .ai_socktype = 0,
      .ai_protocol = 0,
#ifndef _WIN32
      .ai_flags = AI_ADDRCONFIG,
#endif
    };
    char *node = have_node ? caml_stat_strdup(String_val(v_node)) : NULL;
    char *service = have_service ? caml_stat_strdup(String_val(v_service)) : NULL;

    caml_enter_blocking_section();
    r = getaddrinfo(node, service, &hints, &res);
    caml_leave_blocking_section();

    if (node) caml_stat_free_preserving_errno(node);
    if (service) caml_stat_free_preserving_errno(service);
  }

  if (r == 0) {
    struct addrinfo *item;

    for (item = res; item; item = item->ai_next) {
      int tcp = item->ai_socktype == SOCK_STREAM && item->ai_protocol == IPPROTO_TCP;
      int udp = item->ai_socktype == SOCK_DGRAM && item->ai_protocol == IPPROTO_UDP;
#ifdef _WIN32
      /* Winsock leaves the protocol unspecified and uses socket type zero for both transports. */
      if (item->ai_protocol == 0) {
        tcp = item->ai_socktype == 0 || item->ai_socktype == SOCK_STREAM;
        udp = item->ai_socktype == 0 || item->ai_socktype == SOCK_DGRAM;
      }
#endif
      if (tcp || udp) {
        int port;
        switch (item->ai_family) {
          case AF_INET: {
            struct sockaddr_in *ip = (struct sockaddr_in *) item->ai_addr;
            v_host = caml_unix_alloc_inet_addr(&ip->sin_addr);
            port = ip->sin_port;
            break;
          }
          case AF_INET6: {
            struct sockaddr_in6 *ip6 = (struct sockaddr_in6 *) item->ai_addr;
            v_host = caml_unix_alloc_inet6_addr(&ip6->sin6_addr);
            port = ip6->sin6_port;
            break;
          }
          default:
            continue;
        }

        if (!have_service) { port = 0; }

        v_addr = caml_alloc(2, 0);
        Store_field(v_addr, 0, v_host);
        Store_field(v_addr, 1, Val_int(ntohs(port)));

        if (tcp) v_list = cons_addr(caml_hash_variant("Tcp"), v_addr, v_list);
        if (udp) v_list = cons_addr(caml_hash_variant("Udp"), v_addr, v_list);
      }
    }

    freeaddrinfo(res);

    v_result = caml_alloc(1, 0);        // Ok res
    Store_field(v_result, 0, v_list);
    CAMLreturn(v_result);
#ifdef EAI_SYSTEM
  } else if (r == EAI_SYSTEM) {
    caml_uerror("getaddrinfo", v_node);
#endif
  } else {
    v_result = caml_alloc(1, 1);        // Error r
    Store_field(v_result, 0, Val_int(caml_eai_of_unix(r)));
    CAMLreturn(v_result);
  }
}

typedef struct _sockopt {
  int level;
  int optname;
} sockopt;

// Keep in sync with Sockopt.t
static sockopt find_sockopt(value v_id) {
  switch (Int_val(v_id)) {
#ifdef TCP_CORK
    case 0: return (sockopt){ IPPROTO_TCP, TCP_CORK };
#endif
#ifdef TCP_QUICKACK
    case 1: return (sockopt){ IPPROTO_TCP, TCP_QUICKACK };
#endif
#ifdef IP_FREEBIND
    case 2: return (sockopt){ IPPROTO_IP, IP_FREEBIND };
#endif
#ifdef IP_BIND_ADDRESS_NO_PORT
    case 3: return (sockopt){ IPPROTO_IP, IP_BIND_ADDRESS_NO_PORT };
#endif
#ifdef TCP_KEEPIDLE
    case 4: return (sockopt){ IPPROTO_TCP, TCP_KEEPIDLE };
#elif defined(TCP_KEEPALIVE)
    /* macOS uses TCP_KEEPALIVE instead of TCP_KEEPIDLE */
    case 4: return (sockopt){ IPPROTO_TCP, TCP_KEEPALIVE };
#endif
#ifdef TCP_KEEPINTVL
    case 5: return (sockopt){ IPPROTO_TCP, TCP_KEEPINTVL };
#endif
#ifdef TCP_KEEPCNT
    case 6: return (sockopt){ IPPROTO_TCP, TCP_KEEPCNT };
#endif
#ifdef TCP_USER_TIMEOUT
    case 7: return (sockopt){ IPPROTO_TCP, TCP_USER_TIMEOUT };
#endif
#ifdef TCP_MAXSEG
    case 8: return (sockopt){ IPPROTO_TCP, TCP_MAXSEG };
#endif
#ifdef TCP_DEFER_ACCEPT
    case 9: return (sockopt){ IPPROTO_TCP, TCP_DEFER_ACCEPT };
#endif
#ifdef TCP_SYNCNT
    case 10: return (sockopt){ IPPROTO_TCP, TCP_SYNCNT };
#endif
#ifdef TCP_WINDOW_CLAMP
    case 11: return (sockopt){ IPPROTO_TCP, TCP_WINDOW_CLAMP };
#endif
#ifdef __linux__
# ifdef TCP_FASTOPEN
    case 12: return (sockopt){ IPPROTO_TCP, TCP_FASTOPEN };
# endif
#endif
#ifdef IP_LOCAL_PORT_RANGE
    case 13: return (sockopt){ IPPROTO_IP, IP_LOCAL_PORT_RANGE };
#endif
#ifdef IP_MTU_DISCOVER
    case 14: return (sockopt){ IPPROTO_IP, IP_MTU_DISCOVER };
#endif
#ifdef IP_TTL
    case 15: return (sockopt){ IPPROTO_IP, IP_TTL };
#endif
#ifdef IP_MTU
    case 16: return (sockopt){ IPPROTO_IP, IP_MTU };
#endif
#ifdef TCP_LINGER2
    case 17: return (sockopt){ IPPROTO_TCP, TCP_LINGER2 };
#endif
#ifdef TCP_CONGESTION
    case 18: return (sockopt){ IPPROTO_TCP, TCP_CONGESTION };
#endif
  }
  caml_raise_not_found();
}

CAMLprim value caml_eio_sockopt_int_set(value v_fd, value v_id, value v_val) {
  CAMLparam3(v_fd, v_id, v_val);
  sockopt opt = find_sockopt(v_id);
  int ret;
  int val = Int_val(v_val);
#ifdef _WIN32
  SOCKET fd = Socket_val(v_fd);
#else
  int fd = Int_val(v_fd);
#endif
  ret = setsockopt(fd, opt.level, opt.optname, (void *) &val, sizeof(val));
  if (ret == -1) caml_uerror("setsockopt", Nothing);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_eio_sockopt_int_get(value v_fd, value v_id) {
  CAMLparam2(v_fd, v_id);
  sockopt opt = find_sockopt(v_id);
  int ret;
  int val;
#ifdef _WIN32
  SOCKET fd = Socket_val(v_fd);
#else
  int fd = Int_val(v_fd);
#endif
  socklen_t len = sizeof(val);
  ret = getsockopt(fd, opt.level, opt.optname, (void *) &val, &len);
  if (ret == -1) caml_uerror("getsockopt", Nothing);
  CAMLreturn(Val_int(val));
}

CAMLprim value caml_eio_sockopt_string_set(value v_fd, value v_id, value v_val) {
  CAMLparam3(v_fd, v_id, v_val);
  sockopt opt = find_sockopt(v_id);
#ifdef _WIN32
  SOCKET fd = Socket_val(v_fd);
#else
  int fd = Int_val(v_fd);
#endif
  const char *str = String_val(v_val);
  int ret = setsockopt(fd, opt.level, opt.optname, (void *) str, caml_string_length(v_val));
  if (ret == -1) caml_uerror("setsockopt", Nothing);
  CAMLreturn(Val_unit);
}

CAMLprim value caml_eio_sockopt_string_get(value v_fd, value v_id) {
  CAMLparam2(v_fd, v_id);
  CAMLlocal1(v_result);
  sockopt opt = find_sockopt(v_id);
#ifdef _WIN32
  SOCKET fd = Socket_val(v_fd);
#else
  int fd = Int_val(v_fd);
#endif
  char buffer[256];
  socklen_t len = sizeof(buffer);
  int ret = getsockopt(fd, opt.level, opt.optname, (void *) buffer, &len);
  if (ret == -1) caml_uerror("getsockopt", Nothing);
  // At least for TCP_CONGESTION, Linux sets the returned length to min(sizeof(buffer), TCP_CA_NAME_MAX))
  // (16 bytes), even if the actual string is shorter. Therefore, we need to calculate the actual length.
  // Probably any possible result will fit in 16 bytes including the '\0' terminator, but to be safe
  // we avoid reading out-of-bounds even if we don't get a terminator.
  size_t slen = strnlen(buffer, len);
  if (slen == sizeof(buffer))
    caml_invalid_argument("getsockopt: buffer was too small!");
  v_result = caml_alloc_initialized_string(slen, buffer);
  CAMLreturn(v_result);
}

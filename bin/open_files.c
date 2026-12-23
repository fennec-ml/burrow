#include <sys/resource.h>
#ifdef __APPLE__
#include <sys/sysctl.h>
#endif
#include <caml/mlvalues.h>

/* Each connection and each database is an open file. macOS lets a program have 256 and some Linux 1024 at a time unless it asks
   for more, which every program may do up to a limit that it cannot change. */
value burrow_raise_open_files(value unit)
{
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit)) return Val_unit;
  rlim_t most = limit.rlim_max;
#ifdef __APPLE__ /* it says that there is no limit, and has one */
  int each;
  size_t size = sizeof each;
  if (sysctlbyname("kern.maxfilesperproc", &each, &size, NULL, 0) == 0 && most > (rlim_t)each) most = (rlim_t)each;
#endif
  if (limit.rlim_cur < most) {
    limit.rlim_cur = most;
    setrlimit(RLIMIT_NOFILE, &limit);
  }
  return Val_unit;
}

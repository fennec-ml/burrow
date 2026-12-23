#include <limits.h>
#include <sys/resource.h>
#include <caml/mlvalues.h>

/* Each connection and each database is an open file. macOS lets a program have 256 and some Linux 1024 at a time unless it asks
   for more, which every program may do up to a limit that it cannot change. */
value burrow_raise_open_files(value unit)
{
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur < limit.rlim_max) {
    limit.rlim_cur = limit.rlim_max;
#ifdef __APPLE__
    if (limit.rlim_cur > OPEN_MAX) limit.rlim_cur = OPEN_MAX;
#endif
    setrlimit(RLIMIT_NOFILE, &limit);
  }
  getrlimit(RLIMIT_NOFILE, &limit);
  return Val_long(limit.rlim_cur > 1L << 30 ? 1L << 30 : (long)limit.rlim_cur);
}

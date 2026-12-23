#ifdef __APPLE__
#include <mach/mach.h>
#endif
#include <stdio.h>
#include <sys/resource.h>
#include <sys/utsname.h>
#include <unistd.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

value burrow_machine_system(value unit)
{
  CAMLparam1(unit);
  CAMLlocal1(system);
  struct utsname names = {0};
  uname(&names);
  system = caml_alloc_tuple(4);
  Store_field(system, 0, caml_copy_string(names.sysname));
  Store_field(system, 1, caml_copy_string(names.release));
  Store_field(system, 2, caml_copy_string(names.version));
  Store_field(system, 3, caml_copy_string(names.machine));
  CAMLreturn(system);
}

value burrow_machine_memory(value unit)
{
  return Val_long(sysconf(_SC_PHYS_PAGES) * sysconf(_SC_PAGESIZE));
}

value burrow_machine_open_files(value unit)
{
  struct rlimit limit;
  return Val_long(getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur < 1L << 30 ? (long)limit.rlim_cur : 1L << 30);
}

value burrow_machine_usage(value unit)
{
  CAMLparam1(unit);
  CAMLlocal1(usage);
  long resident = 0, addresses = 0;
  struct rusage used = {0};
  getrusage(RUSAGE_SELF, &used);
#ifdef __APPLE__
  struct mach_task_basic_info task;
  mach_msg_type_number_t length = MACH_TASK_BASIC_INFO_COUNT;
  if (task_info(mach_task_self(), MACH_TASK_BASIC_INFO, (task_info_t)&task, &length) == KERN_SUCCESS) {
    resident = task.resident_size;
    addresses = task.virtual_size;
  }
#else
  FILE *file = fopen("/proc/self/statm", "r");
  if (file) {
    if (fscanf(file, "%ld %ld", &addresses, &resident) == 2) {
      addresses *= sysconf(_SC_PAGESIZE);
      resident *= sysconf(_SC_PAGESIZE);
    }
    fclose(file);
  }
#endif
  usage = caml_alloc_tuple(3);
  Store_field(usage, 0, Val_long(resident));
  Store_field(usage, 1, Val_long(addresses));
  Store_field(usage, 2, Val_long(used.ru_majflt));
  CAMLreturn(usage);
}

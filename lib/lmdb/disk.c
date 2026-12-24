#define _GNU_SOURCE 1

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/statvfs.h>
#include <time.h>
#include <unistd.h>

#ifdef __linux__
#include <sys/sysmacros.h>
#include <sys/vfs.h>
#else
#include <sys/param.h>
#include <sys/mount.h>
#include <sys/sysctl.h>
#include <sys/time.h>
#endif

#include "disk.h"
#include "memory.h"

/* ---- writing ------------------------------------------------------------------------------------------------------- */

/* A small commit writes a dozen pages all over the file, and a pwrite for each takes several times as long as everything
   else in it. So they are copied into a mapping of the file, where that is safe: a page that has no place on the disk yet,
   and gets none because the disk is full, would end the process, where a pwrite just fails. */
struct burrow_disk {
  int fd;
  int maps;     /* it is safe here */
  char *map;    /* of the first [window] bytes, or NULL */
  off_t window;
  off_t solid;  /* up to here every page of the file has its place */
  int patience; /* so many writes until holes in the file are looked for again */
  int64_t rest; /* so many bytes until the room on the disk is looked at again */
};

enum { KB = 1 << 10, MB = 1 << 20, LOOK_AT_HOLES = 1000 };

/* These file systems write a page to the place that it has. APFS and XFS may have to find a new one, if the file was cloned. */
static int in_place(int fd) {
#if defined(__linux__)
  struct statfs s;
  return fstatfs(fd, &s) == 0 && (s.f_type == 0x58465342 /* xfs */ || s.f_type == 0xEF53 /* ext4 */ || s.f_type == 0x01021994 /* tmpfs */);
#elif defined(__APPLE__) || defined(__FreeBSD__)
  struct statfs s;
  return fstatfs(fd, &s) == 0 && (strcmp(s.f_fstypename, "apfs") == 0 || strcmp(s.f_fstypename, "ufs") == 0);
#else
  return 0;
#endif
}

burrow_disk *burrow_disk_open(int fd) {
  burrow_disk *d = calloc(1, sizeof *d);
  if (!d) return NULL;
  d->fd = fd;
  d->maps = in_place(fd);
  return d;
}

static void unmap(burrow_disk *d) {
  if (d->map) munmap(d->map, (size_t)d->window);
  d->map = NULL;
  d->window = 0;
}

void burrow_disk_close(burrow_disk *d) {
  unmap(d);
  free(d);
}

/* Twice as much every time: address space is not without end on every system. */
static int widen(burrow_disk *d, off_t to) {
  off_t window = d->window ? d->window : 64 * MB;
  while (window < to) window *= 2;
  unmap(d);
  void *map = mmap(NULL, (size_t)window, PROT_READ | PROT_WRITE, MAP_SHARED, d->fd, 0);
  if (map == MAP_FAILED) return d->maps = 0;
  d->map = map;
  d->window = window;
  return 1;
}

static int room(burrow_disk *d) {
  struct statvfs s;
  const int enough = fstatvfs(d->fd, &s) == 0 && (int64_t)s.f_bavail * (int64_t)s.f_frsize > 256 * (int64_t)MB;
  d->rest = enough ? 64 * MB : 0;
  return enough;
}

int burrow_disk_put(int fd, const void *data, size_t size, off_t at) {
  while (size > 0) {
    ssize_t n = pwrite(fd, data, size, at);
    if (n < 0 && errno != EINTR) return errno;
    if (n > 0) { data = (const char *)data + n; size -= (size_t)n; at += n; }
  }
  return 0;
}

static int put_all(int fd, const struct iovec *parts, int n, size_t size, off_t at) {
  ssize_t done = pwritev(fd, parts, n, at);
  if (done < 0 && errno != EINTR) return errno;
  if (done == (ssize_t)size) return 0;
  size_t skip = done > 0 ? (size_t)done : 0;
  int rc = 0;
  for (int k = 0; k < n && !rc; at += (off_t)parts[k++].iov_len) {
    const size_t gone = skip < parts[k].iov_len ? skip : parts[k].iov_len;
    rc = burrow_disk_put(fd, (const char *)parts[k].iov_base + gone, parts[k].iov_len - gone, at + (off_t)gone);
    skip -= gone;
  }
  return rc;
}

static int zeros(int fd, off_t from, off_t to) {
  static const char zero[1 << 16];
  int rc = 0;
  for (size_t size; from < to && !rc; from += (off_t)size) {
    size = to - from < (off_t)sizeof zero ? (size_t)(to - from) : sizeof zero;
    rc = burrow_disk_put(fd, zero, size, from);
  }
  return rc;
}

/* Inside of the file a hole only means that the mapping ends there: another process may have made the file longer, and APFS
   takes pages for holes that it has not written yet. */
static void look_for_holes(burrow_disk *d, off_t size) {
  if (d->solid >= size || --d->patience >= 0) return;
  const off_t hole = lseek(d->fd, d->solid, SEEK_HOLE);
  if (hole > d->solid) d->solid = hole;
  d->patience = d->solid < size ? LOOK_AT_HOLES : 0;
}

/* Each page that makes the file longer would take a call of its own, which costs ten times what writing it does. So the file
   is a little longer than it has to be. */
static off_t some_more(off_t size) { return size < 8 * 64 * KB ? 64 * KB : size > 8 * MB ? MB : size / 8; }

/* By zeros. LMDB leaves out pages that it has no use for yet, and they have to get their place, too. If they are very many, that would take its
   time: then there is a hole, and what is behind it is written by a call each. */
static void lengthen(burrow_disk *d, off_t size, off_t to) {
  if (to > size && to - size <= 64 * MB && zeros(d->fd, size, to) == 0 && d->solid == size) d->solid = to;
}

static int mapped(burrow_disk *d, size_t size, off_t at) {
  const off_t end = at + (off_t)size;
  if (!d->maps || end > d->solid) return 0;
  return ((d->rest -= (int64_t)size) >= 0 || room(d)) && (end <= d->window || widen(d, end));
}

void *burrow_disk_place(burrow_disk *d, size_t size, off_t at) {
  struct stat s;
  if (mapped(d, size, at)) return d->map + at;
  if (!d->maps || fstat(d->fd, &s)) return NULL;
  const off_t end = at + (off_t)size;
  look_for_holes(d, s.st_size);
  lengthen(d, s.st_size, size >= MB ? at : end > s.st_size ? end + some_more(s.st_size) : 0);
  return mapped(d, size, at) ? d->map + at : NULL;
}

int burrow_disk_write(burrow_disk *d, const struct iovec *parts, int n, size_t size, off_t at) {
  const off_t end = at + (off_t)size;
  const int rc = put_all(d->fd, parts, n, size, at);
  if (!rc && at <= d->solid && end > d->solid) d->solid = end;
  return rc;
}

static int publish(burrow_disk *d, const char *meta, size_t rest, off_t at) {
  static const uint64_t none = 0;
  if (!mapped(d, rest + sizeof none, at)) {
    int rc = burrow_disk_put(d->fd, &none, sizeof none, at + (off_t)rest);
    if (!rc) rc = burrow_disk_put(d->fd, meta, rest, at);
    return rc ? rc : burrow_disk_put(d->fd, meta + rest, sizeof none, at + (off_t)rest);
  }
  _Atomic uint64_t *there = (_Atomic uint64_t *)(d->map + at + rest);
  uint64_t number;
  memcpy(&number, meta + rest, sizeof number);
  atomic_store(there, none);
  atomic_thread_fence(memory_order_seq_cst);
  memcpy(d->map + at, meta, rest);
  atomic_store(there, number);
  return 0;
}

int burrow_disk_publish(burrow_disk *d, const void *meta, size_t size, off_t at) {
  const int rc = publish(d, meta, size - sizeof(uint64_t), at);
  atomic_thread_fence(memory_order_seq_cst); /* who hears of the transaction finds its page, and we see who reads by now */
  return rc;
}

/* ---- syncing ------------------------------------------------------------------------------------------------------- */

/* where the file system does not know of it */
static int unknown(int error) { return error == ENOTSUP || error == EINVAL || error == ENOTTY; }

#ifdef __APPLE__
static int ask(int fd, int what) {
  int rc;
  while ((rc = fcntl(fd, what)) == -1 && errno == EINTR) { }
  return rc == -1 ? errno : 0;
}
#define fdatasync fsync
#endif

/* On macOS fsync only hands the data to the disk, which may keep them in a memory of its own and write them in any order. */
int burrow_disk_send(int fd) {
  int rc;
  while ((rc = fdatasync(fd)) == -1 && errno == EINTR) { }
  return rc == -1 ? errno : 0;
}

int burrow_disk_sync(int fd) {
#ifdef __APPLE__
  int rc = ask(fd, F_FULLFSYNC);
  if (!unknown(rc)) return rc;
#endif
  return burrow_disk_send(fd);
}

int burrow_disk_order(int fd) {
#ifdef __APPLE__
  int rc = ask(fd, F_BARRIERFSYNC);
  if (!unknown(rc)) return rc;
#endif
  return burrow_disk_sync(fd);
}

int burrow_disk_open_names(const char *dir, int *names) {
  *names = open(dir, O_RDONLY | O_CLOEXEC);
  return *names < 0 ? errno : 0;
}

int burrow_disk_send_names(int names) { return fsync(names) == 0 || unknown(errno) ? 0 : errno; }
void burrow_disk_close_names(int names) { close(names); }

int burrow_disk_sync_names(const char *dir) {
  int names, rc = burrow_disk_open_names(dir, &names);
  if (rc) return rc;
  rc = burrow_disk_send_names(names);
  burrow_disk_close_names(names);
  return rc;
}

int burrow_disk_create(const char *path, int *file) {
  *file = open(path, O_RDWR | O_CREAT | O_EXCL | O_CLOEXEC, 0600);
  return *file < 0 ? errno : 0;
}

int burrow_disk_remove(const char *path) { return unlink(path) ? errno : 0; }

/* ---- reading -------------------------------------------------------------------------------------------------------- */

/* Linux reads no more for one call than it takes to be good for the disk, and that is 128 KB or more. */
void burrow_disk_expect(int fd, off_t at, size_t size) {
#ifdef __APPLE__
  struct radvisory part = { .ra_offset = at, .ra_count = size < INT_MAX ? (int)size : INT_MAX };
  fcntl(fd, F_RDADVISE, &part);
#else
  enum { PIECE = 128 * KB };
  for (size_t done = 0; done < size; done += PIECE) posix_fadvise(fd, at + (off_t)done, (off_t)(size - done < PIECE ? size - done : PIECE), POSIX_FADV_WILLNEED);
#endif
}

int burrow_disk_is_near(const void *map, off_t at) {
  const size_t page = (size_t)getpagesize();
  unsigned char there;
  return mincore((char *)map + ((size_t)at & ~(page - 1)), page, (void *)&there) || (there & 1);
}

uint64_t burrow_disk_clock(void) {
#ifdef __aarch64__
  /* The processor does not stop for this, as it would for the system's clock. What it has begun behind a page that is not in memory it begins again when
     the page is there, so the time it took is seen all the same. */
  uint64_t ticks, in_a_second;
  __asm__ volatile("mrs %0, cntvct_el0" : "=r"(ticks));
  __asm__ volatile("mrs %0, cntfrq_el0" : "=r"(in_a_second));
  return (uint64_t)((double)ticks * 1e9 / (double)in_a_second);
#else
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec * 1000000000 + (uint64_t)t.tv_nsec;
#endif
}

/* ---- the system ---------------------------------------------------------------------------------------------------- */

#ifdef __linux__
/* The first line of a file of the system, or nothing if there is no such file. A process that has no room for another open file does not know it now, and
   must not take that for a system that does not say it. */
static int line_of(const char *path, char *line, size_t size) {
  const int file = open(path, O_RDONLY | O_CLOEXEC);
  if (file < 0) return errno == EMFILE || errno == ENFILE ? errno : 0;
  const ssize_t n = read(file, line, size - 1);
  line[n > 0 ? n : 0] = 0;
  line[strcspn(line, "\n")] = 0;
  close(file);
  return 0;
}
#endif

/* what this start of the system is known by, if it is */
static int name_of_start(char name[40]) {
#if defined(__linux__)
  return line_of("/proc/sys/kernel/random/boot_id", name, 40);
#elif defined(__APPLE__)
  size_t size = 40;
  if (sysctlbyname("kern.bootsessionuuid", name, &size, NULL, 0)) name[0] = 0;
#else /* If somebody sets the clock it is another one: a killed process may then lose what it did not wait for, and no more. */
  static const int when[] = { CTL_KERN, KERN_BOOTTIME };
  struct timeval t;
  size_t size = sizeof t;
  if (sysctl(when, 2, &t, &size, NULL, 0) == 0) snprintf(name, 40, "%lld.%06ld", (long long)t.tv_sec, (long)t.tv_usec);
#endif
  return 0;
}

/* The same for the time since the disk was connected. If one is pulled out, what was only in the memory of the system is gone, and when it is back it has the
   number that it had before, and the file as well. Linux counts the disks, of which this can be a part, and macOS makes a new file for each of them. Of a file
   system that is on several disks nothing is known. */
static int name_of_connection(int fd, dev_t device, char name[24]) {
#if defined(__linux__)
  char path[80];
  int rc = 0;
  for (int is_part = 0; !rc && !name[0] && is_part < 2; is_part++) {
    snprintf(path, sizeof path, "/sys/dev/block/%u:%u/%sdiskseq", major(device), minor(device), is_part ? "../" : "");
    rc = line_of(path, name, 24);
  }
  (void)fd;
  return rc;
#elif defined(__APPLE__)
  struct statfs s;
  struct stat disk;
  if (fstatfs(fd, &s) == 0 && stat(s.f_mntfromname, &disk) == 0 && S_ISBLK(disk.st_mode)) snprintf(name, 24, "%llx", (unsigned long long)disk.st_ino);
#else
  (void)fd;
#endif
  (void)device;
  (void)name;
  return 0;
}

int burrow_disk_run(int fd, char name[BURROW_RUN]) {
  char start[40] = "", connection[24] = "";
  struct stat s;
  memset(name, 0, BURROW_RUN);
  int rc = name_of_start(start);
  if (rc || !start[0] || fstat(fd, &s)) return rc;
  if (!(rc = name_of_connection(fd, s.st_dev, connection)))
    snprintf(name, BURROW_RUN, "%s %llx %llx %s", start, (unsigned long long)s.st_dev, (unsigned long long)s.st_ino, connection);
  return rc;
}

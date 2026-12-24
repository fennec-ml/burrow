/* LMDB as Burrow uses it. mdb.c is as it was released, but for what mdb.awk says. It is taken in here as a whole, and midl.c with it,
   for it keeps most functions to itself, and leaves.c, ahead.c, between.c, sound.c, pages.c, together.c and draft.c need some. A part of what it asks the
   system for is answered in another way: its pages are written by disk.c, its two locks among processes are those of lock.c, in the
   place of named semaphores, and what every key and every page needs has a quicker way here. */

#define _GNU_SOURCE 1

#include <errno.h>
#include <fcntl.h>
#include <semaphore.h>
#include <string.h>
#include <sys/uio.h>
#include <unistd.h>

#include "bytes.h"
#include "env.h"
#include "leaves.h"
#include "memory.h"

static ssize_t write_pages(MDB_env *, const struct iovec *parts, int n, off_t at);
static burrow_lock *lock_named(MDB_env *, const char *name, int first);
static _Thread_local int in_a_hurry;

static ssize_t write_page(MDB_env *env, const void *data, size_t size, off_t at) {
  const struct iovec part = { (void *)data, size };
  return write_pages(env, &part, 1, at);
}

static int take(burrow_lock *l) { return (errno = burrow_lock_take(l, !in_a_hurry)) ? -1 : 0; }

/* as memcmp, but keys are short, and to look for one takes a dozen of these */
static inline int compare_bytes(const void *a, const void *b, size_t n) {
  const unsigned char *x = a, *y = b;
  for (; n >= 8; x += 8, y += 8, n -= 8) {
    const uint64_t p = load_big(x), q = load_big(y);
    if (p != q) return p < q ? -1 : 1;
  }
  for (; n; x++, y++, n--) if (*x != *y) return *x < *y ? -1 : 1;
  return 0;
}

#if defined __linux__ && !defined __GLIBC__
/* musl moves what overlaps word by word, and LMDB closes the gap in a page after each entry that it takes out. */
static void *move(void *to, const void *from, size_t size) {
  char between[4096];
  if (size > sizeof between) return memmove(to, from, size);
  return memcpy(to, memcpy(between, from, size), size);
}
#define memmove move
#endif

/* Nothing of what else this process has in its memory is to get into the file. LMDB would fill each page with zeros before
   it copies another one over it. MDB_NOMEMINIT saves that, and new memory is cleaned here: a page, or the last of several,
   for the others are always filled. */
static void *clean(size_t size) {
  enum { LARGEST_PAGE = 1 << 16 };
  if (size <= LARGEST_PAGE) return calloc(1, size);
  char *m = malloc(size);
  if (m) memset(m + size - LARGEST_PAGE, 0, LARGEST_PAGE);
  return m;
}

#define MDB_USE_POSIX_SEM 1
#define MDB_OWNERDEAD EOWNERDEAD /* then LMDB repairs what has to be */
#define mdb_mutex_consistent(lock) 0
#define CACHELINE 128 /* as Apple's are; and so a lock file is not taken for one that has LMDB's own locks */

#define memcmp compare_bytes
#undef malloc
#define malloc(size) clean(size)
#define pwrite(fd, data, size, at) write_page(env, data, size, at)
#define writev(fd, parts, n) write_pages(env, parts, n, wpos)
#define lseek(fd, at, whence) ((whence) == SEEK_SET ? 0 : lseek(fd, at, whence))
#define sem_t burrow_lock
#define sem_open(name, flags, ...) lock_named(env, name, (flags) & O_CREAT)
#define sem_close(lock) 0
#define sem_unlink(name) 0
#define sem_wait(lock) take(lock)
#define sem_post(lock) burrow_lock_give(lock)

#include "mdb_sound.c"

#undef memcmp
#undef memmove
#undef malloc
#define malloc(size) burrow_malloc(size)
#undef pwrite
#undef writev
#undef lseek
#undef sem_t
#undef sem_open
#undef sem_close
#undef sem_unlink
#undef sem_wait
#undef sem_post

#include "midl.c"

/* ---- the parts ---- */

static void outgrow(burrow_env *, void *map, size_t size);
static void end_draft(MDB_txn *);
static int finish(burrow_env *, MDB_txn *);
static int settled(burrow_env *);
static void not_ready(burrow_env *, uint64_t id);
static int without_notes(burrow_env *, int copy);

/* As LMDB compares them. Few keys are longer than 16 bytes, and those are looked at by eight. */
static inline int compare(const MDB_val *key, const MDB_node *node) {
  size_t n = key->mv_size, m = NODEKSZ(node);
  bytes a = key->mv_data, b = NODEKEY(node);
  if (n >= 8 && m >= 8) {
    uint64_t x = load_big(a), y = load_big(b);
    if (x == y && n == m && n <= 16) x = load_big(a + n - 8), y = load_big(b + n - 8);
    if (x != y || (n == m && n <= 16)) return (x > y) - (x < y);
  }
  return compare_text(a, n, b, m);
}

/* Eight bytes of a key, behind the first [passed] ones and with zeros behind its end. If it has fewer itself those before it are read as well: a node has as
   many in front of its key. */
static inline uint64_t eight_behind(bytes key, uint32_t size, uint32_t passed) {
  if (size >= passed + 8) return load_big(key + passed);
  return size > passed ? load_big(key + size - 8) << 8 * (passed + 8 - size) : 0;
}

static inline uint64_t eight_of(const MDB_node *node, uint32_t passed) { return eight_behind(NODEKEY(node), NODEKSZ(node), passed); }

/* As [compare], for those that are alike in the eight bytes at this place and in all before it. Afterwards it is the place where they are not. */
static inline int compare_from(const MDB_val *key, const MDB_node *node, uint32_t *at) {
  const bytes a = key->mv_data, b = NODEKEY(node);
  const uint32_t n = (uint32_t)key->mv_size, m = NODEKSZ(node), both = n < m ? n : m;
  while (both >= *at + 40 && memcmp(a + *at + 8, b + *at + 8, 32) == 0) *at += 32;
  while (both >= *at + 8) {
    *at += 8;
    const uint64_t x = eight_behind(a, n, *at), y = eight_behind(b, m, *at);
    if (x != y) return x < y ? -1 : 1;
  }
  return (n > m) - (n < m);
}

static __attribute__((noinline)) int compare_alike(const MDB_val *key, const MDB_node *node) {
  uint32_t at = 0;
  return compare_from(key, node, &at);
}

/* as [compare] */
static inline int order(const sought *s, const MDB_node *node) {
  const uint64_t other = eight_of(node, 0);
  return s->eight != other ? s->eight < other ? -1 : 1 : compare_alike(&s->key, node);
}

#include "sound.c"
#include "leaves.c"
#include "between.c"
#include "map.c"
#include "pages.c"
#include "together.c"
#include "draft.c"

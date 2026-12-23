/* A part of lmdb.c: the addresses where the file is read.

   LMDB maps a file once, with all the addresses that it may ever need. They cost no memory, but a process has only 128
   terabytes of them, and may have thousands of databases open. So the first map is a small one. Before it is full there is a
   larger one of the same file, through which everybody reads from then on. The smaller one stays until the file is closed,
   for some have pointers into it. */

enum { SMALLEST = 1 << 20, LARGER = 8 };

/* A gigabyte of the 64 terabytes that a file usually can have, or more, so that there is room for twice of what is there. */
static size_t first_map(const char *dir, size_t most) {
  char path[PATH_MAX];
  struct stat s;
  size_t size = most >> 16 > SMALLEST ? most >> 16 : SMALLEST;
  snprintf(path, sizeof path, "%s/data.mdb", dir);
  if (stat(path, &s) == 0) while (size < 2 * (size_t)s.st_size) size *= LARGER;
  return size < most ? size : most;
}

static void outgrow(burrow_env *b, void *at, size_t size) { b->outgrown[b->outgrowns++] = (struct iovec){ at, size }; }

/* If the system does not give as much, half of it will do, and with none at all LMDB says when the map is full. */
static void enlarge(burrow_env *b, size_t wanted) {
  MDB_env *env = b->lmdb;
  pthread_mutex_lock(&b->enlarging);
  const size_t now = env->me_mapsize;
  size_t size = now;
  void *map = MAP_FAILED;
  while (size < wanted) size *= LARGER;
  if (size > b->most && wanted <= b->most) size = b->most;
  for (; size > now && size >= wanted; size /= 2)
    if ((map = mmap(NULL, size, PROT_READ, MAP_SHARED, env->me_fd, 0)) != MAP_FAILED) break;
  if (map != MAP_FAILED && make_sound(b, size / env->me_psize)) munmap(map, size);
  else if (map != MAP_FAILED) {
    outgrow(b, env->me_map, now);
    env->me_map = map;
    env->me_mapsize = size;
    for (int k = 0; k < NUM_METAS; k++) env->me_metas[k] = METADATA((char *)map + (size_t)k * env->me_psize);
    atomic_thread_fence(memory_order_release); /* who finds that there are more pages finds the map that has them, and [b->sound] */
    env->me_maxpg = size / env->me_psize;
  }
  pthread_mutex_unlock(&b->enlarging);
}

static void unmap_outgrown(burrow_env *b) {
  while (b->outgrowns) {
    const struct iovec map = b->outgrown[--b->outgrowns];
    munmap(map.iov_base, map.iov_len);
  }
}

void burrow_make_room(MDB_txn *txn, size_t bytes) {
  MDB_env *env = txn->mt_env;
  burrow_env *b = env->me_userctx;
  const size_t wanted = 2 * txn->mt_next_pgno * env->me_psize + bytes;
  if (env->me_mapsize < wanted && env->me_mapsize < b->most) enlarge(b, wanted < b->most ? wanted : b->most);
}

/* Another process has written more than there is room for here. */
static int follow(burrow_env *b) {
  MDB_env *env = b->lmdb;
  const size_t there = (mdb_env_pick_meta(env)->mm_last_pg + 1) * env->me_psize;
  if (env->me_mapsize < there) enlarge(b, 2 * there);
  return env->me_mapsize < there ? ENOMEM : 0;
}

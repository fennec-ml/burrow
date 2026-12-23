/* LMDB 1.0.0: an ordinary mdb_put fails with MDB_PAGE_FULL. This is not part of the library, but what its authors would need.

     cc page_full.c mdb.c midl.c && ./a.out

   A node whose key and data have odd sizes takes NODESIZE + EVEN(key) + EVEN(data) bytes and its place in mp_ptrs. Where
   mdb_page_split looks for the point at which both halves fit, it counts EVEN(NODESIZE + key + sizeof(indx_t) + data): two bytes
   less for each. So the half that gets the new node can be more than a page. This line would be right:

     psize += NODESIZE + EVEN(NODEKSZ(node)) + sizeof(indx_t); */

#include "lmdb.h"
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

static void check(const char *what, int rc) { if (rc) { printf("%s: %s\n", what, mdb_strerror(rc)); exit(1); } }

static void put(MDB_txn *txn, MDB_dbi dbi, int number, size_t size) {
  static char bytes[65536];
  char name[8];
  snprintf(name, sizeof name, "%05d", number);
  MDB_val key = { 5, name }, data = { size, bytes };
  check("mdb_put", mdb_put(txn, dbi, &key, &data, 0));
}

int main(void) {
  char dir[] = "/tmp/page_full.XXXXXX";
  MDB_env *env; MDB_txn *txn; MDB_dbi dbi; MDB_stat stat;
  if (!mkdtemp(dir) || chdir(dir)) return 2;
  check("mdb_env_create", mdb_env_create(&env));
  check("mdb_env_open", mdb_env_open(env, ".", 0, 0600));
  unlink("data.mdb"); unlink("lock.mdb"); rmdir(dir);
  check("mdb_txn_begin", mdb_txn_begin(env, NULL, 0, &txn));
  check("mdb_dbi_open", mdb_dbi_open(txn, NULL, 0, &dbi));
  check("mdb_stat", mdb_stat(txn, dbi, &stat));
  /* the first half of a page's nodes are small, the others larger: 18 and 54 bytes, two of them padding */
  int room = stat.ms_psize - 24, small = 18, large = 54, half = room / (small + large);
  for (int n = 0; n < half; n++) put(txn, dbi, 2 * n, 1);
  for (int n = half; n < 2 * half; n++) put(txn, dbi, 2 * n, large - small + 1);
  /* one more among the larger ones, for which they leave no room */
  put(txn, dbi, 2 * half + 21, room - half * large + half - 16);
  puts("ok");
  return 0;
}

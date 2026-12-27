/* Which tables a transaction has used. LMDB goes through all that are open when one begins, and again when it ends: with thousands of them that takes
   ten times as long as to find a document. Here it has a list, and the others stay as they are from one use of the transaction to the next, for a
   table that others know of is never closed. mdb.c takes this in, see mdb.awk. */

#define DB_USED 0x40 /* it is in the list */
enum { MANY = sizeof((MDB_txn *)0)->mt_uses / sizeof(MDB_dbi) };

/* before its record is read, or when it is new */
static void use_table(MDB_txn *txn, MDB_dbi table) {
  if (txn->mt_dbflags[table] & DB_USED) return;
  txn->mt_dbflags[table] |= DB_USED;
  if (txn->mt_used < MANY) txn->mt_uses[txn->mt_used] = table;
  txn->mt_used++;
}

/* These are their numbers, behind the two that LMDB has for itself. If there is no room for them in the list, it is all tables. */
static int are_listed(const MDB_txn *txn) { return txn->mt_used <= MANY; }
static int used_tables(const MDB_txn *txn) { return are_listed(txn) ? CORE_DBS + (int)txn->mt_used : (int)txn->mt_numdbs; }
static int used_table(const MDB_txn *txn, int k) { return k < CORE_DBS || !are_listed(txn) ? k : (int)txn->mt_uses[k - CORE_DBS]; }

/* for a child, and for its parent when it is committed */
static void use_the_same(MDB_txn *txn, const MDB_txn *other) {
  txn->mt_used = other->mt_used;
  memcpy(txn->mt_uses, other->mt_uses, sizeof txn->mt_uses);
}

/* When it begins. The record of a table says where its tree begins, and is good as long as the state is the one that the transaction has read or
   left. What was new to it then may have been given up, and its number stand for another table. */
static void set_up_tables(MDB_txn *txn) {
  enum { THERE = DB_VALID | DB_USRVALID };
  const MDB_env *env = txn->mt_env;
  const int reads = F_ISSET(txn->mt_flags, MDB_TXN_RDONLY);
  const txnid_t state = reads ? txn->mt_txnid : txn->mt_txnid - 1, none = (txnid_t)-1;
  const int same = txn->mt_records == state;
  unsigned kept = 0;
  if (!txn->mt_known || !are_listed(txn)) {
    memset(txn->mt_dbflags + CORE_DBS, 0, txn->mt_numdbs - CORE_DBS);
    txn->mt_known = CORE_DBS;
    txn->mt_used = 0;
  }
  for (unsigned k = 0; k < txn->mt_used; k++) {
    const MDB_dbi table = txn->mt_uses[k];
    unsigned char *flags = txn->mt_dbflags + table;
    if (!same || *flags & DB_NEW) *flags = THERE | DB_STALE;
    else { *flags &= ~DB_DIRTY; txn->mt_uses[kept++] = table; }
  }
  txn->mt_used = kept;
  for (MDB_dbi k = txn->mt_known; k < txn->mt_numdbs; k++) {
    if (!reads) txn->mt_dbiseqs[k] = env->me_dbiseqs[k];
    txn->mt_dbs[k].md_flags = env->me_dbflags[k] & PERSISTENT_FLAGS;
    txn->mt_dbflags[k] = THERE | DB_STALE;
  }
  txn->mt_known = txn->mt_numdbs;
  txn->mt_records = reads ? state : none; /* until it is committed */
}

/* The open tables by their names. Those whose names come to the same number are a chain, from the last one that was opened to the first.
   One at a time opens tables, and others may look for theirs meanwhile. So it is counted before and after a chain is changed, and who sees the count
   change, or finds it odd, looks at all tables as LMDB does. */

static MDB_dbi *chain_of(MDB_env *env, const char *name) {
  enum { CHAINS = sizeof env->me_named / sizeof *env->me_named };
  unsigned n = 2166136261u;
  for (; *name; name++) n = (n ^ (unsigned char)*name) * 16777619u;
  return env->me_named + (n ^ n >> 15) % CHAINS;
}

static void change_chain(MDB_env *env, MDB_dbi *at, MDB_dbi table) {
  __atomic_add_fetch(&env->me_naming, 1, __ATOMIC_SEQ_CST);
  __atomic_store_n(at, table, __ATOMIC_RELEASE);
  __atomic_add_fetch(&env->me_naming, 1, __ATOMIC_SEQ_CST);
}

static void note_name(MDB_env *env, MDB_dbi table, int was_hole) {
  MDB_dbi *chain = chain_of(env, env->me_dbxs[table].md_name.mv_data);
  if (was_hole) env->me_holes--;
  change_chain(env, &env->me_dbxs[table].md_next, *chain);
  change_chain(env, chain, table);
}

static void forget_name(MDB_env *env, MDB_dbi table, const char *name) {
  MDB_dbi *at = chain_of(env, name);
  while (*at && *at != table) at = &env->me_dbxs[*at].md_next;
  if (*at) change_chain(env, at, env->me_dbxs[table].md_next);
  if (table < env->me_numdbs) env->me_holes++; /* behind them there is room anyway */
}

/* 0 when there is none, and that is only sure when nobody has changed a chain meanwhile. What is not this transaction's yet is not looked at. */
static MDB_dbi table_named(MDB_txn *txn, const char *name, size_t size, int *is_sure) {
  MDB_env *env = txn->mt_env;
  const unsigned count = __atomic_load_n(&env->me_naming, __ATOMIC_SEQ_CST);
  MDB_dbi table = __atomic_load_n(chain_of(env, name), __ATOMIC_ACQUIRE);
  for (unsigned steps = 0; table && steps < env->me_maxdbs; steps++) {
    const MDB_dbx *it = env->me_dbxs + table;
    if (table < txn->mt_numdbs && it->md_name.mv_size == size && !strcmp(name, it->md_name.mv_data)) return table;
    table = __atomic_load_n(&it->md_next, __ATOMIC_ACQUIRE);
  }
  *is_sure = !(count & 1) && __atomic_load_n(&env->me_naming, __ATOMIC_SEQ_CST) == count;
  return 0;
}

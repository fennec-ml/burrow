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
   left. What was new to it then may have been given up, and its number stand for another table. What is new now may be just coming from another
   domain. */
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
  for (MDB_dbi k = txn->mt_known; k < txn->mt_numdbs && env->me_dbflags[k] & MDB_VALID; txn->mt_known = ++k) {
    if (!reads) txn->mt_dbiseqs[k] = env->me_dbiseqs[k];
    txn->mt_dbs[k].md_flags = env->me_dbflags[k] & PERSISTENT_FLAGS;
    txn->mt_dbflags[k] = THERE | DB_STALE;
  }
  txn->mt_records = reads ? state : none; /* until it is committed */
}

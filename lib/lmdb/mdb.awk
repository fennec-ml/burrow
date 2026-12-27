# What is otherwise in mdb.c than LMDB 1.0 has it. It fails with an LMDB that does not have these lines any more.

function put(from, to,    at) {
  at = index($0, from)
  if (!at) return
  $0 = substr($0, 1, at - 1) to substr($0, at + length(from))
  changes++
}

{
  # A key of odd length gets one byte more, and that is not counted where a page is split. So one half could be too small for what goes
  # there, and an ordinary put failed with MDB_PAGE_FULL. page_full.c shows it, for LMDB's authors.
  put("psize += NODESIZE + NODEKSZ(node)", "psize += NODESIZE + EVEN(NODEKSZ(node))")

  # What comes behind all others gets a page of its own, and the full one stays as it is. LMDB takes an entry along with it unless it was told that this
  # is so, by MDB_APPEND, and then two pages of three have room for another one.
  put("/* Create a right sibling. */", "if (IS_LEAF(mp) && newindx >= nkeys && !(nflags & MDB_SPLIT_REPLACE)) { for (i = mc->mc_top; i > 0 && mc->mc_ki[i-1] + 1u == NUMKEYS(mc->mc_pg[i-1]); i--); if (i == 0) nflags |= MDB_APPEND; }")

  # Its pages are looked at before they are used, see sound.c.
  put("static int  MDB_PAGE_GET(MDB_cursor *mc, pgno_t pgno, int numpgs, MDB_page **mp);", "#include \"sound.h\"\n#include \"tables.h\"")
  put("mdb_page_get(mc, pg, numpgs, mp)", "page_of_tree(mc, pg, mp)")
  put("MDB_PAGE_GET(mc, ovp.op_pgno, ovp.op_pages, &omp)", "page_of_value(mc, &ovp, &omp)")
  put("MDB_PAGE_GET(&mc, ovp.op_pgno, ovp.op_pages, &omp)", "page_of_value(&mc, &ovp, &omp)")
  put("MDB_PAGE_GET(mc, NODEPGNO(indx), 1, &mp)", "page_beside(mc, NODEPGNO(indx), move_right, &mp)")
  put("MDB_PAGE_GET(&mc, pg, 1, &mp)", "page_beside(&mc, pg, 1, &mp)")
  put("rc = mdb_cursor_sibling(mc, 1);", "rc = page_behind(mc);")
  put("MDB_PAGE_GET(mc, NODEPGNO(node), 1, &mn.mc_pg[mn.mc_top])", "page_alike(mc, NODEPGNO(node), &mn.mc_pg[mn.mc_top])")
  put("if (!IS_LEAF(mp)) {", "if (!is_leaf_reached(mc)) {")
  put("mdb_midl_sort(free_pgs);", "mdb_midl_sort(free_pgs); if (!is_list(txn, free_pgs, MDB_IDL_SIZEOF(free_pgs))) return MDB_CORRUPTED;")
  put("i = idl[0];", "if (!is_list(txn, idl, data.mv_size)) { rc = MDB_CORRUPTED; goto fail; } i = idl[0];")
  put("last = *(txnid_t*)key.mv_data;", "if (*(txnid_t *)key.mv_data < last) { rc = MDB_CORRUPTED; goto fail; } last = *(txnid_t *)key.mv_data;")

  # Tables are in the first one only, and not in one another.
  put("rc = mdb_env_cwalk(my, &db.md_root, ni->mn_flags & F_DUPDATA);", "rc = flags ? MDB_CORRUPTED : mdb_env_cwalk(my, &db.md_root, F_SUBDATA);")

  # Without memory for a page there is none to write to, and what a transaction in another one has is freed once.
  put("ret->mp_flags = 0;", "if (ret) ret->mp_flags = 0;")
  put("/* mt_rpages belongs to parent */", "txn->mt_u.dirty_list = NULL; /* by mdb_txn_end */")

  # It has a list of the tables that a transaction uses, and goes through that instead of through all that are open, see tables.h.
  put("MDB_dbi\t\tmt_numdbs;", "MDB_dbi\t\tmt_numdbs, mt_known, mt_used, mt_uses[128]; txnid_t mt_records;")
  put("txn->mt_numdbs = env->me_numdbs;", "txn->mt_numdbs = __atomic_load_n(&env->me_numdbs, __ATOMIC_ACQUIRE); set_up_tables(txn); if (0)")
  put("memcpy(txn->mt_dbiseqs, env->me_dbiseqs, env->me_maxdbs * sizeof(unsigned int));", "")
  put("if (*mc->mc_dbflag & DB_STALE) {", "if (*mc->mc_dbflag & DB_STALE) { use_table(mc->mc_txn, mc->mc_dbi);")
  put("txn->mt_dbflags[slot] = dbflag;", "txn->mt_dbflags[slot] = dbflag; use_table(txn, slot);")
  put("txn->mt_numdbs = parent->mt_numdbs;", "txn->mt_numdbs = parent->mt_numdbs; use_the_same(txn, parent);")
  put("parent->mt_numdbs = txn->mt_numdbs;", "parent->mt_numdbs = txn->mt_numdbs; use_the_same(parent, txn);")
  put("for (i = src->mt_numdbs; --i >= 0; ) {", "for (int k = used_tables(src); --k >= 0; ) { i = used_table(src, k);")
  put("for (i = txn->mt_numdbs; --i >= 0; ) {", "for (int k = used_tables(txn); --k >= 0; ) { i = used_table(txn, k);")
  put("for (i = CORE_DBS; i < txn->mt_numdbs; i++) {", "for (int k = used_tables(txn); --k >= CORE_DBS; ) { i = used_table(txn, k);")
  put("for (i = n; --i >= CORE_DBS;) {", "for (i = n; --i >= (int)__atomic_load_n(&env->me_numdbs, __ATOMIC_RELAXED);) {") # the new ones are behind the others

  # It looks for the name of a table among those of all that are open. Here only those are compared that come to the same number, see tables.h.
  put("MDB_val\t\tmd_name;", "MDB_dbi\t\tmd_next; MDB_val\t\tmd_name;")
  put("MDB_dbx\t\t*me_dbxs;", "MDB_dbi\t\tme_named[1024]; unsigned me_naming, me_holes; MDB_dbx\t\t*me_dbxs;")
  put("/* Is the DB already open? */", "int is_sure; if ((i = table_named(txn, name, strlen(name) + 1, &is_sure))) { *dbi = i; return MDB_SUCCESS; }")
  put("size = strlen(name) + 1;", "size = strlen(name) + 1; if (is_sure && !txn->mt_env->me_holes) goto not_open;")
  put("/* If no free slot and max hit, fail */", "not_open:")
  put("txn->mt_dbxs[slot].md_name.mv_size = size;", "txn->mt_dbxs[slot].md_name.mv_size = size; note_name(txn->mt_env, slot, unused != 0);")
  put("env->me_dbxs[i].md_name.mv_size = 0;", "forget_name(env, i, ptr); env->me_dbxs[i].md_name.mv_size = 0;")
  put("env->me_dbxs[dbi].md_name.mv_size = 0;", "forget_name(env, dbi, ptr); env->me_dbxs[dbi].md_name.mv_size = 0;")

  # Others read while tables are opened and the map grows. Who finds more tables, or room for more pages, finds all that belongs to them: how many there
  # are is written last, and read first. For the pages that were there before any of the maps will do, and the first one always has the two meta pages.
  put("env->me_numdbs = n;", "__atomic_store_n(&env->me_numdbs, n, __ATOMIC_RELEASE);")
  put("env->me_maxpg < txn->mt_next_pgno", "__atomic_load_n(&env->me_maxpg, __ATOMIC_ACQUIRE) < txn->mt_next_pgno")
  put("char\t\t*me_map;", "char\t\t*volatile me_map;")
  put("mdb_size_t\tme_mapsize;", "volatile mdb_size_t\tme_mapsize;")
  put("off += (char *)mp - env->me_map;", "off += toggle * env->me_psize + PAGEHDRSZ;")

  # There can be pages that nobody uses, and burrow_copy says how many the copy has.
  put("rc = MDB_INCOMPATIBLE;	/* page leak or corrupt DB */", "rc = MDB_SUCCESS;")

  # A meta page that finds no room on the disk refuses its transaction and nothing else: its number is 0 while it is written, see pages.c.
  if ($0 == "\t\tenv->me_flags |= MDB_FATAL_ERROR;") { $0 = ""; changes++ }
  print
}

END { exit changes != 47 }

/* A database file as Burrow has it open: the environment of LMDB, and what is added to it. */

#ifndef BURROW_ENV_H
#define BURROW_ENV_H

#include <pthread.h>
#include <setjmp.h>
#include <stdatomic.h>
#include <stdint.h>
#include <sys/uio.h>

#include "disk.h"
#include "mdb_names.h"
#include "lmdb.h"
#include "lock.h"
#include "midl.h"

/* A state of the database is what a transaction leaves behind: the meta page that everything in it is reached from. Whether
   a file has this state is told by the number of the file, and by a sum over the first pages of the two trees. */
enum { BURROW_META = 136 };
typedef struct {
  uint64_t id; /* the number of the transaction, never 0 */
  uint64_t file, roots;
  unsigned char meta[BURROW_META];
} burrow_state;

/* What the processes that have the file open share: the first page of sync.mdb. */
enum { BURROW_NOTES = 4 };
typedef struct {
  char run[BURROW_RUN]; /* when the rest was written; see [burrow_disk_run] */
  burrow_lock_word readers, writer, recorder, trips;
  _Atomic uint32_t syncs;       /* whether somebody wants to be safe from a power failure, and is */
  _Atomic uint32_t error;       /* what the disk said when it failed; nothing is written any more until the file is opened anew */
  _Atomic uint64_t synced;      /* the last state that is on the disk, and recorded there */
  _Atomic uint64_t recorded[2]; /* the states that a power failure may lead back to */
  _Atomic uint32_t waits;       /* the process that wants to hear of more; see bell.c */
  _Atomic uint32_t giving;      /* the process that is giving a time to what it writes */
  _Atomic uint64_t settled;     /* and it is later than this */
  /* The last state that a commit of several databases has made ready here, or 0; see together.c. Everybody who reads looks at it, and hardly anybody ever
     changes it: so it is not beside what each commit changes. */
  _Alignas(128) _Atomic uint64_t ready;
  _Atomic uint64_t prepared[BURROW_NOTES]; /* and all those whose decisions are still needed, each in the place of its note */
  _Atomic uint32_t turn;                   /* the place of the last one */
} burrow_shared;

enum { BURROW_WANTED = 1, BURROW_SAFE };

typedef struct { uint64_t page, by; } burrow_birth;

typedef struct {
  MDB_env *lmdb;
  char *dir;
  int syncs;

  /* map.c */
  size_t most; /* bytes that the file can grow to */
  pthread_mutex_t enlarging;
  struct iovec outgrown[48]; /* each map at least twice as large as the one before it, and what [sound] was for it */
  int outgrowns;

  /* sound.c */
  _Atomic unsigned char *_Atomic sound; /* two bits for each page of the map: whether it was looked at */
  size_t sound_size;
  _Atomic uint64_t pages;       /* that the file has had */
  jmp_buf way_out;
  int watched;

  /* ahead.c */
  _Atomic unsigned far; /* bit by bit, which kinds of pages were not in memory the last time */

  int is_draft; /* see draft.c: then it has nothing of what follows */

  /* lmdb.c and pages.c */
  burrow_shared *shared;
  burrow_lock readers, writer;
  burrow_disk *disk;
  burrow_birth *births; /* which transaction wrote a page, for pages written lately */
  struct { uint64_t *at; unsigned n; } older; /* the states before the last one that somebody is at */
  MDB_IDL kept;         /* of the pages that the last transaction freed, those that they see */
  int taken;            /* the others are taken */
  MDB_txn *hold;        /* a reader that keeps LMDB from taking pages, for a moment */
  int fenced;           /* the record behind all others is there */
  uint64_t again;       /* from this transaction on there are some that were kept, or 0 */
  uint64_t held_back;   /* how many transactions found a reader of an older state */
  struct { uint64_t by; size_t n; } freed; /* the pages whose list is still in memory: of its last transaction, or 0 */

  /* together.c */
  _Atomic int is_deciding; /* a commit of several databases that this process has made ready here: none of them has it yet */

  /* syncer.c */
  int file; /* sync.mdb */
  burrow_lock recorder, trips; /* [trips] of the data file to the disk: one at a time */
  pthread_mutex_t mutex; /* over all that follows */
  pthread_cond_t wake, done;
  pthread_t thread;
  enum { NONE, RUNNING, OVER /* it ended by itself, and is to be joined */ } life;
  int asleep, stop;
  int writing, pinned;
  MDB_txn *pin, *next;
  uint64_t written; /* the last transaction of this process */
  uint64_t wanted;  /* the last one that somebody waits for */
} burrow_env;

/* An int that comes back is 0, an errno or a number of LMDB. */

/* ---- map.c ---- */

/* To be called before so many bytes are written: from then on there are addresses for them, and for as much again as the file
   has. */
void burrow_make_room(MDB_txn *, size_t bytes);

/* ---- sound.c ---- */

/* What LMDB says to a call that writes with this transaction. It may notice then that a page is in two places, and would end the program. Here the
   transaction is good for nothing any more but to be aborted. */
#define BURROW_WATCHED(txn, call) ({                       \
  burrow_env *env_ = mdb_env_get_userctx(mdb_txn_env(txn)); \
  int rc_;                                                  \
  env_->watched = 1;                                        \
  if (_setjmp(env_->way_out)) rc_ = burrow_given_up(txn);   \
  else rc_ = (call);                                        \
  env_->watched = 0;                                        \
  rc_;                                                      \
})
enum { BURROW_GIVEN_UP = -30700 /* no number of LMDB */ };
int burrow_given_up(MDB_txn *);

/* Nothing is in the table any more, even if its pages are damaged. */
int burrow_empty(MDB_txn *, MDB_dbi);

/* ---- pages.c ---- */

/* The file can grow to [most] bytes. The directory is named from the root on. */
int burrow_open(const char *dir, size_t most, unsigned max_dbs, unsigned max_readers, int syncs, burrow_env **);

/* It is closed also if something comes back: then what was written last is not saved. */
int burrow_close(burrow_env *);

/* Closes it and deletes its files. EBUSY, and they stay, if another process has them open, or somebody has written since the
   next transaction was to have the number [next]. */
int burrow_destroy(burrow_env *, uint64_t next);

/* Into an existing directory. The copy is on the disk when it is done. */
int burrow_copy(burrow_env *, const char *dir, int compact);

/* EBUSY if it would have to wait and is not to: for another process, or for the disk. */
int burrow_begin_write(burrow_env *, int wait, MDB_txn **);

/* One that writes on from the state of this reader, who has to stay until it is over. Nobody else sees anything of it, and it can only be aborted.
   If it has written a gigabyte, or into too many pages, it is MDB_MAP_FULL or MDB_TXN_FULL. */
int burrow_begin_draft(burrow_env *, MDB_txn *reader, MDB_txn **);

/* the bytes of memory that it has for what it has written */
uint64_t burrow_drafted(MDB_txn *);

/* Whatever comes back, the transaction is over. [id] is its number, or 0 if it wrote nothing: then the next one has it. */
int burrow_commit(MDB_txn *, uint64_t *id);
int burrow_commit_child(MDB_txn *);

/* any transaction, also one that reads, or a child */
void burrow_abort(MDB_txn *);

/* Here they are open for this transaction alone until it is committed, or it shares them. If others were opened since it began it does not know all of
   them, and opens none (MDB_BAD_TXN): it would give the number of one of those to another. */
int burrow_open_table(MDB_txn *, const char *name, int create, MDB_dbi *);
void burrow_share_tables(MDB_txn *);
int burrow_knows_tables(const MDB_txn *);

/* A transaction that reads, new or used again. */
int burrow_begin_read(burrow_env *, MDB_txn **);

uint64_t burrow_newest(burrow_env *);

/* Keeps the pages of all states from [id] on, as a reader would. The transaction is one that was reset; 0 lets go. */
void burrow_pin(MDB_txn *, uint64_t id);

void burrow_state_of(MDB_txn *reader, burrow_state *);
int burrow_state_fits(int data, const burrow_state *);
int burrow_state_restore(int data, const burrow_state *, int again); /* also if it is there already */
uint64_t burrow_state_newest(int data); /* the number of the one that the file has */

/* The first state of a new file; and whether one has none yet. */
int burrow_state_begin(int data);
int burrow_state_none(int data);

/* Whether the last state can be one of this file, before anything is read because of it: MDB_CORRUPTED if not. */
int burrow_state_look(int data, size_t most);

/* ---- together.c ---- */

/* What these transactions of several databases have written is there from now on, in all of them, or it is in none. Each only has to be committed, and if
   this process cannot do that any more, another one does. After a power failure it is in all of them or in none, too. No other commit has this name. If
   something comes back, all of them are over, and nothing has happened. If nobody can say whether the disk has it, nothing comes back, but those that are to
   be safe have failed then: see [burrow_syncer_wait]. The list may have another order afterwards. They are [apart] if they are on several disks: until each of
   those that are to be safe has saved this by itself, it needs the disk of another one when it is opened. */
int burrow_prepare(MDB_txn **, int n, const char *name, int *apart);

/* Before somebody reads: what a process that was killed has left to do is done. */
void burrow_put_in_place(burrow_env *);
static inline void burrow_look(burrow_env *b) { if (atomic_load_explicit(&b->shared->ready, memory_order_relaxed)) burrow_put_in_place(b); }

/* A commit of several databases is about to change this one, and may have changed others already. One that this process is still deciding has not. */
int burrow_is_coming(burrow_env *);

/* When the file is opened after a power failure: [last] is the last state that was saved here, and becomes the one that was decided later, if there is one. */
int burrow_decided(burrow_env *, int data, burrow_state *last);

/* This state is safe here without the decisions about it and those before it, and they get their marks. Whoever writes over the notes later sees to it that
   the disk has those. But if somebody was killed, or the power has failed, nobody knows how far that had come: then it is made [certain]. */
int burrow_settle(burrow_env *, int data, uint64_t id, int certain);

/* 64 bits of FNV-1a, begun with [BURROW_SUM] */
#define BURROW_SUM 0xcbf29ce484222325u
uint64_t burrow_sum(uint64_t sum, const void *data, size_t size);

/* ---- syncer.c ---- */

/* One process at a time opens or closes the file. If it is killed meanwhile, the next one begins anew. */
int burrow_syncer_enter(burrow_env *);
void burrow_syncer_leave(burrow_env *);

/* Between the two. [first]: nobody else has the file open. Every process has the byte of its number locked in the file
   [locks]. That is [me], and not always the one that the system gave it. */
int burrow_syncer_open(burrow_env *, int locks, uint32_t me, int first);
void burrow_syncer_close(burrow_env *);

/* Around each transaction that writes, inside of the writer's lock; [id] is 0 if it left nothing. */
int burrow_syncer_begin(burrow_env *, uint64_t newest, int wait);
void burrow_syncer_end(burrow_env *, uint64_t id);

/* This state is from another process, which may be gone. It is saved like one of ours, for those who have seen it count on it. */
void burrow_syncer_adopt(burrow_env *, uint64_t id);

/* until this state is on the disk */
int burrow_syncer_wait(burrow_env *, uint64_t id);

/* The disk has failed: nothing is written any more before the file is opened anew. */
void burrow_syncer_fail(burrow_env *, int rc);

/* [trip] is one of disk.h, for the data file or its name. As long as that is open, it goes to the disk in no other way: for the thread that saves, for commits
   of several, for who closes or drops the database. If the disk fails, that is the last time that it is asked, for it may say of what is lost that all is
   well. */
int burrow_to_disk(burrow_env *, int file, int (*trip)(int));

/* Ends the thread, after it has saved what this process has written if that is still wanted. */
int burrow_syncer_stop(burrow_env *, int wanted);

/* ---- bell.c ---- */

/* A queue that can be read from after another process has rung. It is for one who has said that he waits, and only once:
   when he has heard it he says so again, and then looks for what is new. */
int burrow_bell_open(burrow_env *, int *queue);
void burrow_bell_heard(int queue);
void burrow_bell_wait(burrow_env *);

/* When something was committed. It costs nothing if no other process waits. */
void burrow_bell_ring(burrow_env *);

/* The time that a transaction gets, shortly before it is committed, has to be later than the one that comes back. That it
   is given is over with the transaction, or when the process is killed. */
uint64_t burrow_time_give(burrow_env *);
void burrow_time_given(burrow_env *);

/* Nothing gets this time or an earlier one from now on. 0 if there may be something that has one and is not committed yet. */
int burrow_time_settle(burrow_env *, uint64_t time);

#endif

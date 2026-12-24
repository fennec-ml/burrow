/* A source that gives the fields of documents in all forms that a vector can have, one by chance for each batch, and puts something wrong wherever nobody is to
   look. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <errno.h>
#include <math.h>
#include <stdlib.h>

#include "arena.h"
#include "gather.h"
#include "outside.h"

enum { COUNTS = 1, SURE = 2 /* what OCaml says of a document */ };

typedef struct {
  source source;
  gathering *gathering;
  arena *kept;
  item *documents, *now;
  uint8_t *flags, *passing; /* what lies there is written over by the next batch */
  uint32_t fields, deciding, count, at, rows;
  uint64_t seed, first, chosen[WORDS], sure[WORDS];
  slot *slots, *coded;  /* ROWS for each field, and 256 */
  vector *vectors;
  uint8_t *codes;
  double *doubles;
  int64_t *longs;
  uint64_t *ints, *others;
  long forms[LONGS + 1];
} recoded;

#define Recoded_val(v) ((recoded *)Nativeint_val(v))

static uint32_t chance(recoded *r, uint32_t of) {
  r->seed = r->seed * 6364136223846793005ull + 1442695040888963407ull;
  return (uint32_t)(r->seed >> 33) % of;
}

static const slot wrong = { .type = STRING, .size = 0x7fffffff, .whole = 8 };

static int same_slot(const slot *a, const slot *b) { return a->type == b->type && a->names == b->names && a->size == b->size && a->whole == b->whole; }

/* The values of a field in one of the forms, if they fit into it. Rows that are not [asked] get something wrong. */
static void recode(recoded *r, uint32_t field, const uint64_t *asked) {
  vector *v = &r->vectors[field];
  slot *slots = r->slots + (size_t)field * ROWS, *coded = r->coded + (size_t)field * 256;
  uint8_t *codes = r->codes + (size_t)field * ROWS;
  double *doubles = r->doubles + (size_t)field * ROWS;
  int64_t *longs = r->longs + (size_t)field * ROWS;
  uint64_t *ints = r->ints + (size_t)field * WORDS, *others = r->others + (size_t)field * WORDS;
  const enum form form = (enum form)chance(r, LONGS + 1);
  *v = (vector){ .form = SLOTS, .slots = slots };
  for (uint32_t i = 0; i < r->rows; i++) if (!has_bit(asked, i)) slots[i] = wrong;
  switch (form) {
    case SLOTS: break;
    case SAME: {
      int first = -1;
      for_each_row(row, asked, r->rows) {
        if (first < 0) first = (int)row;
        if (!same_slot(&slots[row], &slots[first])) goto done;
      }
      coded[0] = first < 0 ? wrong : slots[first];
      *v = (vector){ .form = SAME, .slots = coded };
      break;
    }
    case CODES: {
      uint32_t n = 0;
      const int twice = chance(r, 2);
      memset(codes, 255, ROWS);
      coded[255] = wrong;
      for_each_row(row, asked, r->rows) {
        uint32_t code = twice ? chance(r, n + 1) : 0;
        while (code < n && !same_slot(&coded[code], &slots[row])) code++;
        if (code == n) { if (n == 255) goto done; coded[n++] = slots[row]; }
        codes[row] = (uint8_t)code;
      }
      *v = (vector){ .form = CODES, .count = n, .slots = coded, .codes = codes };
      break;
    }
    case DOUBLES: case LONGS: {
      const int of_longs = form == LONGS, type = (int[]){ INT32, INT64, DATE }[chance(r, 3)];
      int any_int = 0, any_other = 0;
      memset(ints, 0, WORDS * 8);
      memset(others, 0, WORDS * 8);
      for (uint32_t row = 0; row < r->rows; row++) {
        const slot s = slots[row];
        doubles[row] = chance(r, 2) ? 1 : NAN;
        longs[row] = 1;
        if (of_longs ? s.type == type : s.type == DOUBLE) { doubles[row] = s.real; longs[row] = s.whole; }
        else if (!of_longs && s.type == INT32) { doubles[row] = (double)s.whole; set_bit(ints, row); any_int = 1; }
        else { set_bit(others, row); any_other = 1; continue; }
        slots[row] = wrong;
      }
      *v = (vector){ .form = form, .type = (uint8_t)type, .slots = any_other ? slots : NULL, .doubles = doubles, .longs = longs, .ints = any_int || chance(r, 2) ? ints : NULL,
                     .others = any_other || chance(r, 2) ? others : NULL };
    }
  }
done:
  r->forms[v->form]++;
}

static int next_rows(source *s, batch *b) {
  recoded *r = (recoded *)s;
  if (r->at == r->count) return MDB_NOTFOUND;
  const uint32_t left = r->count - r->at, some = chance(r, 8) == 0 ? 0 : chance(r, 3) ? 1 + chance(r, 5) : 1 + chance(r, ROWS), with_documents = chance(r, 2);
  r->rows = some < left ? some : left;
  r->now = r->documents + r->at;
  /* one place for all, over and over again */
  if (r->passing) {
    size_t size = 0;
    for (uint32_t i = 0; i < r->rows; i++) size += r->now[i].document.mv_size;
    memset(r->passing, 0xAA, size);
    for (uint32_t i = 0, at = 0; i < r->rows; at += (uint32_t)r->now[i++].document.mv_size)
      r->now[i].document.mv_data = memcpy(r->passing + at, r->now[i].document.mv_data, r->now[i].document.mv_size);
  }
  memset(r->chosen, 0, sizeof r->chosen);
  memset(r->sure, 0, sizeof r->sure);
  for (uint32_t i = 0; i < r->rows; i++) {
    if (r->flags[r->at + i] & COUNTS) set_bit(r->chosen, i);
    if (r->flags[r->at + i] & SURE) set_bit(r->sure, i);
  }
  for (uint32_t from = 0; from < r->rows; from += GATHERED) {
    const uint32_t n = r->rows - from < GATHERED ? r->rows - from : GATHERED;
    batch part = { 0 };
    uint64_t all[WORDS];
    if (!gather_rows(r->gathering, r->now + from, n, &part)) return ENOMEM;
    set_all(all, n);
    part.chosen = all;
    if (!gather_others(r->gathering, &part)) return ENOMEM;
    for (uint32_t f = 0; f < r->fields; f++) for (uint32_t row = 0; row < n; row++) r->slots[(size_t)f * ROWS + from + row] = slot_at(&part.fields[f], row);
  }
  for (uint32_t f = 0; f < r->deciding; f++) recode(r, f, r->chosen);
  for (uint32_t f = r->deciding; f < r->fields; f++) r->vectors[f] = (vector){ .form = SAME, .slots = &wrong };
  *b = (batch){ .rows = r->rows, .passing = r->passing != NULL, .size = 100 * r->rows, .first = r->first, .chosen = r->chosen, .sure = r->sure, .fields = r->vectors,
                .documents = with_documents ? r->now : NULL };
  r->first += r->rows;
  r->at += r->rows;
  return MDB_SUCCESS;
}

static int fill_rows(source *s, batch *b) {
  recoded *r = (recoded *)s;
  for (uint32_t f = r->deciding; f < r->fields; f++) recode(r, f, b->chosen);
  return MDB_SUCCESS;
}

static int document_at(source *s, uint32_t row, item *to) { *to = ((recoded *)s)->now[row]; return MDB_SUCCESS; }

/* The fields of these documents, each with its flags. [passing]: they go with their batch. */
value burrow_test_recode(value paths, value deciding, value raws, value flags, value passing, value seed) {
  recoded *r = calloc(1, sizeof(recoded));
  size_t all = 0;
  r->source = (source){ next_rows, fill_rows, document_at };
  r->fields = (uint32_t)Wosize_val(paths);
  r->deciding = Int_val(deciding);
  r->gathering = gathering_of(outside(paths, 0, 0, &r->kept), r->fields);
  r->seed = (uint64_t)Long_val(seed);
  r->count = length(raws);
  r->documents = malloc(r->count * sizeof(item) + 1);
  r->flags = malloc(r->count + 1);
  for (uint32_t i = 0; i < r->count; i++, raws = Field(raws, 1), flags = Field(flags, 1)) {
    r->documents[i] = item_of(Field(raws, 0));
    r->documents[i].sure = 0;
    r->flags[i] = (uint8_t)Int_val(Field(flags, 0));
    all += r->documents[i].document.mv_size;
  }
  if (Bool_val(passing)) r->passing = malloc(all + 1);
  const size_t fields = r->fields + 1;
  r->slots = malloc(fields * ROWS * sizeof(slot));
  r->coded = malloc(fields * 256 * sizeof(slot));
  r->vectors = malloc(fields * sizeof(vector));
  r->codes = malloc(fields * ROWS);
  r->doubles = malloc(fields * ROWS * sizeof(double));
  r->longs = malloc(fields * ROWS * sizeof(int64_t));
  r->ints = malloc(fields * WORDS * 8);
  r->others = malloc(fields * WORDS * 8);
  return caml_copy_nativeint((intnat)r);
}

/* how many vectors there were of each form */
value burrow_test_recode_close(value v) {
  recoded *r = Recoded_val(v);
  value counts = caml_alloc_tuple(LONGS + 1);
  for (int i = 0; i <= LONGS; i++) Field(counts, i) = Val_long(r->forms[i]);
  forget_gathering(r->gathering);
  forget(r->kept);
  free(r->documents);
  free(r->flags);
  free(r->passing);
  free(r->slots);
  free(r->coded);
  free(r->vectors);
  free(r->codes);
  free(r->doubles);
  free(r->longs);
  free(r->ints);
  free(r->others);
  free(r);
  return counts;
}

value burrow_test_recode_all(value *argv, int argn) { (void)argn; return burrow_test_recode(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]); }

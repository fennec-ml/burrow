#include "unwritten.h"

#include "alike.h"
#include "heap.h"

const wanted_key *answer_to(unwritten *u, const slot *v) {
  while (u->turn < u->answered) {
    const wanted_key *w = &wanted_keys(u)[u->turn++];
    if (w->value.at == v->at && w->value.size == v->size && w->value.type == v->type) return w;
  }
  ask(u, v);
  return NULL;
}

/* Calculate.place, with a link of the list and the headers */
enum { PLACE = 3, IN_LIST = PLACE + 4 };

static value place_of(heap *h, raw v) {
  const value p = block(h, PLACE, 0);
  Field(p, 0) = Val_long((intnat)v.at);
  Field(p, 1) = Val_long(v.size);
  Field(p, 2) = Val_long(v.type);
  return p;
}

value list_unwritten(const unwritten *u) {
  CAMLparam0();
  CAMLlocal1(list);
  heap h = { NULL, NULL, NULL };
  list = Val_emptylist;
  for (uint32_t i = n_asked(u); i-- > u->answered;) {
    room(&h, IN_LIST, (size_t)(i - u->answered + 1) * IN_LIST);
    list = block2(&h, 0, place_of(&h, in_place((slot *)&wanted_keys(u)[i].value)), list);
  }
  CAMLreturn(list);
}

int write_them(unwritten *u, value keys) {
  for (; u->answered < n_asked(u); u->answered++, keys = Field(keys, 1)) {
    wanted_key *w = (wanted_key *)u->asked.at + u->answered;
    w->at = u->answers.size;
    w->size = caml_string_length(Field(keys, 0));
    if (!put(&u->answers, String_val(Field(keys, 0)), w->size)) return 0;
  }
  return 1;
}

/* What the rest has to know of the inside of QuickJS, see inside.c. */

#ifndef BURROW_INSIDE_H
#define BURROW_INSIDE_H

#include "quickjs/quickjs.h"

/* The numbers of the kinds of objects that are not JavaScript's own. */
extern const JSClassID burrow_first_class;
#define DOCUMENTS (burrow_first_class)
#define VALUES (burrow_first_class + 1)
#define KEYS (burrow_first_class + 2)
#define STAMPS (burrow_first_class + 3)
#define SOURCES (burrow_first_class + 4)
#define PLACES (burrow_first_class + 5)

/* where the turns are counted until it asks again whether others are to go on */
int *burrow_turns_left(JSContext *ctx);

/* Half of a pair of surrogates is no character, and becomes the one that stands for that, which has as many bytes. */
void mend(uint8_t *at, size_t size);

/* The name of a field, as long as it is one: NULL if it is a symbol. Of one that is not plain ASCII a copy is made, which [burrow_named] gives back. */
typedef struct { const char *at; size_t size; char number[16]; const char *copy; } field_name;
bool burrow_name(JSContext *ctx, JSAtom atom, field_name *n);
static inline void burrow_named(JSContext *ctx, field_name *n) { if (n->copy) JS_FreeCString(ctx, n->copy); }

/* An object that asks C for its fields, as long as nobody changed it or wants to know all of them. Then it gets them all, in their order: [burrow_unfold] calls
   [burrow_all_of], which is somewhere else and calls [burrow_put_field] for each, and it is like any other from then on. What was read before can be kept with
   it. */
bool burrow_is_folded(JSValueConst obj);
int burrow_unfold(JSContext *ctx, JSValueConst obj); /* or -1, with an exception */
int burrow_to_change(JSContext *ctx, JSValueConst obj); /* that, before it is changed */
bool burrow_is_readable(JSContext *ctx, JSValueConst obj);
bool burrow_may_change(JSContext *ctx, JSValueConst obj); /* it is going to be, if it can */
int burrow_all_of(JSContext *ctx, JSValueConst obj, JSValueConst kept); /* or -1, with an exception */
void burrow_put_field(JSContext *ctx, JSValueConst obj, JSAtom name, JSValue v); /* this name is given away */
JSAtom burrow_hidden_name(JSContext *ctx);                                       /* for what an object has and no function can see */
void burrow_keep(JSContext *ctx, JSValueConst obj, JSAtom name, JSValue v); /* unless there is one already */
JSValue burrow_kept(JSContext *ctx, JSValueConst kept, JSAtom name); /* or JS_UNINITIALIZED */
bool burrow_has_kept(JSValueConst obj);

/* obj.name = v, for nothing if it is that already */
void burrow_set(JSContext *ctx, JSValueConst obj, JSAtom name, JSValueConst v);

/* whether it can be another document, because nobody can tell it from a new one: only so many know of it, and nothing was done to it */
bool burrow_is_as_new(JSValueConst obj, JSValueConst prototype, int users);

/* a list of so many elements, which are undefined at first, and where they are */
JSValue burrow_list(JSContext *ctx, uint32_t size, JSValue **elements);

/* the milliseconds of a date, or NaN */
double burrow_time(JSValueConst date);
/* The name of the hours that a date is told in, as [ (CET)], and dates as they are written in no language: with the year, the month and all else that
   QuickJS has made of it. Both say how long they are. */
int burrow_zone(char *to, size_t size, JSValueConst date);
int burrow_local_date(char *to, size_t size, bool has_day, bool has_time, const double *fields);

#endif

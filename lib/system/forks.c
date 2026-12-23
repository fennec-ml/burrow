/* How often this process, or one that it comes from, was forked. It is asked for each id that is made, and so the system is not. */

#include <pthread.h>

#include <caml/mlvalues.h>

static intnat forks;
static void forked(void) { forks++; }

value burrow_watch_forks(value unit) { return Val_long(pthread_atfork(NULL, NULL, forked)); }
value burrow_forks(value unit) { return Val_long(forks); }

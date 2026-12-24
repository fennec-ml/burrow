/* A child that was forked has none of its parent's other threads. If one of them was waiting for a condition, OCaml destroys that in the child as soon as it
   finds it unused, and glibc waits there until nobody waits for it any more, which is for ever. That is between those two, and happens to whoever forks beside a
   thread that is idle: Eio has some. Here it is not what is looked at, so nobody is waited for. */

#include <pthread.h>

int pthread_cond_destroy(pthread_cond_t *cond) {
  (void)cond;
  return 0;
}

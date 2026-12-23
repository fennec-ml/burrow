/* One queue of the system for all sockets: to wait for what arrives at any of them costs the same, however many there are. */

#include <errno.h>
#include <fcntl.h>
#include <unistd.h>

#ifdef __linux__
#include <sys/epoll.h>
#else
#include <sys/types.h>
#include <sys/event.h>
#include <sys/time.h>
#endif

#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

value burrow_arrivals_queue(value unit)
{
#ifdef __linux__
  const int queue = epoll_create1(EPOLL_CLOEXEC);
#else
  const int queue = kqueue();
  if (queue >= 0) fcntl(queue, F_SETFD, FD_CLOEXEC);
#endif
  if (queue < 0) caml_uerror("arrivals", Nothing);
  return Val_int(queue);
}

/* Once, and it is told with this number. What is there already counts. */
value burrow_arrivals_expect(value queue, value socket, value number)
{
#ifdef __linux__
  struct epoll_event once = { .events = EPOLLIN | EPOLLRDHUP | EPOLLONESHOT, .data = { .u64 = (uint64_t)Long_val(number) } };
  int rc = epoll_ctl(Int_val(queue), EPOLL_CTL_MOD, Int_val(socket), &once);
  if (rc < 0 && errno == ENOENT) rc = epoll_ctl(Int_val(queue), EPOLL_CTL_ADD, Int_val(socket), &once);
#else
  struct kevent once;
  EV_SET(&once, Int_val(socket), EVFILT_READ, EV_ADD | EV_ONESHOT, 0, 0, (void *)Long_val(number));
  const int rc = kevent(Int_val(queue), &once, 1, NULL, 0, NULL);
#endif
  if (rc < 0) caml_uerror("arrivals", Nothing);
  return Val_unit;
}

enum { AT_ONCE = 64 };

/* The numbers of those that were expected and are there, as many as [into] has room for. */
value burrow_arrivals_take(value queue, value into)
{
  const int room = Wosize_val(into) < AT_ONCE ? (int)Wosize_val(into) : AT_ONCE;
#ifdef __linux__
  struct epoll_event found[AT_ONCE];
  const int n = epoll_wait(Int_val(queue), found, room, 0);
  for (int k = 0; k < n; k++) Field(into, k) = Val_long((long)found[k].data.u64);
#else
  struct kevent found[AT_ONCE];
  const struct timespec at_once = { 0, 0 };
  const int n = kevent(Int_val(queue), NULL, 0, found, room, &at_once);
  for (int k = 0; k < n; k++) Field(into, k) = Val_long((long)found[k].udata);
#endif
  return Val_long(n < 0 ? 0 : n);
}

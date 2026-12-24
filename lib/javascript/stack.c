#define _GNU_SOURCE
#include "stack.h"

#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#ifndef MAP_NORESERVE
#define MAP_NORESERVE 0
#endif

void *burrow_stack(size_t above) {
  const size_t page = (size_t)sysconf(_SC_PAGESIZE), size = STACK_SIZE;
  uint8_t *all = mmap(NULL, 2 * size, PROT_NONE, MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
  if (all == MAP_FAILED) return NULL;
  uint8_t *at = (uint8_t *)(((uintptr_t)all + size - 1) & ~(uintptr_t)(size - 1));
  if (at > all) munmap(all, (size_t)(at - all));
  munmap(at + size, (size_t)(all + size - at));
  /* below it is nothing, so whoever goes too far does not write into what belongs to others */
  if (mprotect(at + page, size - page, PROT_READ | PROT_WRITE)) { munmap(at, size); return NULL; }
  return at + size - ((above + 15) & ~(size_t)15);
}

void burrow_give_stack_back(void *end) { munmap((void *)((uintptr_t)end & ~(uintptr_t)(STACK_SIZE - 1)), STACK_SIZE); }

/* What a function may not change for whoever calls it goes onto the stack that is left, and comes from the one that is gone to. */

#if defined(__APPLE__)
#define NAME(name) "_" name
#define ABOUT(name) ".private_extern _" name "\n"
#else
#define NAME(name) name
#define ABOUT(name) ".hidden " name "\n.type " name ", %function\n"
#endif

#if defined(__aarch64__)

enum { SAVED = 20 /* words */, RETURN = 11 };

__asm__(".text\n.p2align 4\n.globl " NAME("burrow_go_over") "\n" ABOUT("burrow_go_over") NAME("burrow_go_over") ":\n"
        "  sub sp, sp, #160\n"
        "  stp x19, x20, [sp, #0]\n"
        "  stp x21, x22, [sp, #16]\n"
        "  stp x23, x24, [sp, #32]\n"
        "  stp x25, x26, [sp, #48]\n"
        "  stp x27, x28, [sp, #64]\n"
        "  stp x29, x30, [sp, #80]\n"
        "  stp d8, d9, [sp, #96]\n"
        "  stp d10, d11, [sp, #112]\n"
        "  stp d12, d13, [sp, #128]\n"
        "  stp d14, d15, [sp, #144]\n"
        "  mov x9, sp\n"
        "  str x9, [x0]\n"
        "  mov sp, x1\n"
        "  ldp x19, x20, [sp, #0]\n"
        "  ldp x21, x22, [sp, #16]\n"
        "  ldp x23, x24, [sp, #32]\n"
        "  ldp x25, x26, [sp, #48]\n"
        "  ldp x27, x28, [sp, #64]\n"
        "  ldp x29, x30, [sp, #80]\n"
        "  ldp d8, d9, [sp, #96]\n"
        "  ldp d10, d11, [sp, #112]\n"
        "  ldp d12, d13, [sp, #128]\n"
        "  ldp d14, d15, [sp, #144]\n"
        "  add sp, sp, #160\n"
        "  ret\n");

void *burrow_begin_on(void *end, void (*run)(void)) {
  void **at = (void **)end - SAVED;
  memset(at, 0, SAVED * sizeof *at);
  at[RETURN] = (void *)run;
  return at;
}

#elif defined(__x86_64__)

__asm__(".text\n.p2align 4\n.globl " NAME("burrow_go_over") "\n" ABOUT("burrow_go_over") NAME("burrow_go_over") ":\n"
        "  pushq %rbp\n"
        "  pushq %rbx\n"
        "  pushq %r12\n"
        "  pushq %r13\n"
        "  pushq %r14\n"
        "  pushq %r15\n"
        "  movq %rsp, (%rdi)\n"
        "  movq %rsi, %rsp\n"
        "  popq %r15\n"
        "  popq %r14\n"
        "  popq %r13\n"
        "  popq %r12\n"
        "  popq %rbx\n"
        "  popq %rbp\n"
        "  retq\n");

void *burrow_begin_on(void *end, void (*run)(void)) {
  void **at = (void **)end - 8; /* where a function begins, there is one address more on the stack than a multiple of 16 bytes */
  memset(at, 0, 8 * sizeof *at);
  at[6] = (void *)run;
  return at;
}

#else

/* the way of the C library, which asks the system each time */
#include <ucontext.h>

void burrow_go_over(void **from, void *to) {
  ucontext_t here;
  *from = &here;
  swapcontext(&here, to);
}

void *burrow_begin_on(void *end, void (*run)(void)) {
  const size_t size = (sizeof(ucontext_t) + 63) & ~(size_t)63, room = STACK_SIZE / 2;
  ucontext_t *first = (ucontext_t *)((uint8_t *)end - size);
  getcontext(first);
  first->uc_stack.ss_sp = (uint8_t *)first - room;
  first->uc_stack.ss_size = room;
  first->uc_link = NULL;
  makecontext(first, run, 0);
  return first;
}

#endif

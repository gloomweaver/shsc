// Runtime for compiled programs: memory, exceptions, big integers, files.
// Object layout is described in clif.rs.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <locale.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#include <math.h>
#include <poll.h>
#include <setjmp.h>
#include <signal.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <termios.h>
#include <time.h>
#include <unistd.h>
#include <wctype.h>

#include "unicode.h"
#include "os.h"

typedef int64_t W;
typedef uint64_t U;
typedef unsigned __int128 UU;
typedef W *P;


#ifdef SHSC_REPL
// Code arrives while the runtime runs, so these are filled in later.
static W (*hs_enter_eval)(W), (*hs_enter_apply1)(W, W), (*hs_enter_apply2)(W, W, W);
static char *hs_reraise;
static char *live_data, *live_top;  // top-level objects of the code loaded so far
static int serving = 1;
#else
extern P hs_main;
extern W hs_enter_eval(W), hs_enter_apply1(W, W), hs_enter_apply2(W, W, W);
extern char hs_reraise[];
enum { serving = 0 };
#endif
W hs_raise(W exc, W self);

static int argc_;
static char **argv_;

static void die(const char *msg, int code) {
  const char *n = argv_ ? strrchr(argv_[0], '/') : 0;
  fflush(stdout);
  fprintf(stderr, "%s: %s\n", n ? n + 1 : argv_ ? argv_[0] : "hs", msg);
  _exit(code);
}

// ----- memory -----

#include "gc.h"
static volatile sig_atomic_t interrupted;  // Ctrl-C at the interactive prompt
static void interrupt(void);
// Loops that allocate nothing come here when the timer has fired.
W hs_loop_tick(void) {
  if (tick && !held) {
    int e = errno;
    preempt();
    errno = e;
  }
  return 0;
}
// A size below zero, or one that no machine has, is a mistake of the program, such as
// bounds that are far too wide. Nothing may be made of it.
#define MOST ((U)1 << 44)  // words
static void sized(U words) {
  if (words > MOST) die("heap exhausted: an array of this size cannot be made", 251);
}
W hs_new_array(W n, W x) {
  sized(n);
  P p = alloc(n + 2);
  p[0] = ARRAY | (n + 2 <= BIGGEST ? (n + 2) << 8 : 0);
  p[1] = n;
  for (W i = 0; i < n; i++) p[i + 2] = x;
  return (W)p;
}
W hs_new_bytes(W n) {
  sized((U)n / 8);
  P p = alloc_bytes((n + 7) / 8 + 2);
  p[1] = n;
  memset(p + 2, 0, (n + 7) / 8 * 8);
  return (W)p;
}
// Not cleared, unlike the above.
W hs_new_raw(W n) {
  sized((U)n / 8);
  P p = alloc_bytes((n + 7) / 8 + 2);
  p[1] = n;
  return (W)p;
}
// Never moves.
W hs_new_pinned(W n, W align) {
  sized((U)n / 8), sized(align);
  W size = (n + 7) / 8 + 2;
  P p = pinned_alloc(size, align < 16 ? 16 : align);
  p[0] = BYTES | (size <= BIGGEST ? size << 8 : 0);
  p[1] = n;
  return (W)p;
}
W hs_is_pinned(P p) { return region(p) - 1 > 2; }  // nursery and old blocks
W hs_move(void *to, void *from, W n) { return memmove(to, from, n), 0; }
W hs_set_bytes(void *p, W c, W n) { return memset(p, c, n), 0; }
W hs_compare(void *a, void *b, W n) { return memcmp(a, b, n); }
W hs_c_length(char *s) { return strlen(s); }
// Arrays of pointers and of bytes both have their size there.
W hs_shrink(P p, W n) { return p[1] = n, 0; }
W hs_copy_array(P from, W i, P to, W k, W n) {
  memmove(to + 2 + k, from + 2 + i, n * 8);
  if (!young(to))
    for (W j = 0; j < n; j++) hs_write(&to[2 + k + j]);
  return 0;
}
W hs_clone_array(P from, W i, W n) {
  P p = (P)hs_new_array(n, 0);
  memcpy(p + 2, from + 2 + i, n * 8);
  if (!young(p))
    for (W j = 0; j < n; j++) hs_write(&p[2 + j]);
  __asm__ volatile("" : : "r"(from));
  return (W)p;
}
static W past_ind(W x) {
  while (region(x) - 1 < 6 && (*(P)x & 0xff) == IND) x = ((P)x)[1];
  return x;
}
W hs_same(W a, W b) { return a == b || past_ind(a) == past_ind(b); }
W hs_wide_quot(U hi, U lo, U d) { return ((unsigned __int128)hi << 64 | lo) / d; }
W hs_wide_rem(U hi, U lo, U d) { return ((unsigned __int128)hi << 64 | lo) % d; }
W hs_float_bits(float f) {
  unsigned n;
  memcpy(&n, &f, 4);
  return n;
}
float hs_float_from_bits(W x) {
  unsigned n = x;
  float f;
  memcpy(&f, &n, 4);
  return f;
}
W hs_pdep(U x, U m) {
  U r = 0;
  for (U b = 1; m; m &= m - 1, b <<= 1)
    if (x & b) r |= m & -m;
  return r;
}
W hs_pext(U x, U m) {
  U r = 0;
  for (U b = 1; m; m &= m - 1, b <<= 1)
    if (x & m & -m) r |= b;
  return r;
}

// ----- exceptions -----

typedef struct Frame {
  jmp_buf buf;
  struct Frame *prev;
  W exc, mask, handler;
} Frame;

// ----- threads: coroutines on their own stacks, switched by a timer -----

typedef struct Msg {
  W exc;
  struct Thread *from;
  struct Msg *next;
} Msg;
enum { RUNNING, ON_MVAR, ON_DELAY, ON_THROW, ON_HOLE, ON_CHANGE, ON_FD, FINISHED };
typedef struct Thread {
  W head;  // looks like a constructor
  W id;
  struct Thread *next, *all_next, *all_prev;
  void *sp;
  void *fp;  // where to begin looking for frames
  char *stack;
  size_t size;
  Frame *top;
  Msg *pending;
  W mask, state;
  W died;    // by an exception
  W doomed;  // deadlocked: gets its exception even when masked
  W hit;     // an exception ended its wait
  P mvar;    // what it waits for
  W val;     // what it gives or got
  W op;      // take, read or put
  int fd, events;  // for `poll`
  U wake;
  W io;
  W marked;  // by the collector
} Thread;
static Thread first, *cur = &first, *all = &first, *run_head, *run_tail;
static W threads = 1, ids = 1;
static W exceptions[5];  // NonTermination, BlockedIndefinitelyOnMVar, ..OnSTM, StackOverflow, UserInterrupt
#define top (cur->top)

void hs_switch(void **save, void *sp);
#if defined __aarch64__
__asm__(".text\n.p2align 2\n.globl " SYM(hs_switch) "\n" SYM(hs_switch) ":\n"
        "sub sp, sp, #160\nstp x19, x20, [sp]\nstp x21, x22, [sp, #16]\nstp x23, x24, [sp, #32]\n"
        "stp x25, x26, [sp, #48]\nstp x27, x28, [sp, #64]\nstp x29, x30, [sp, #80]\n"
        "stp d8, d9, [sp, #96]\nstp d10, d11, [sp, #112]\nstp d12, d13, [sp, #128]\nstp d14, d15, [sp, #144]\n"
        "mov x9, sp\nstr x9, [x0]\nmov sp, x1\n"
        "ldp x19, x20, [sp]\nldp x21, x22, [sp, #16]\nldp x23, x24, [sp, #32]\n"
        "ldp x25, x26, [sp, #48]\nldp x27, x28, [sp, #64]\nldp x29, x30, [sp, #80]\n"
        "ldp d8, d9, [sp, #96]\nldp d10, d11, [sp, #112]\nldp d12, d13, [sp, #128]\nldp d14, d15, [sp, #144]\n"
        "add sp, sp, #160\nret\n");
enum { SAVED = 20, RETURN = 11 };
#else
__asm__(".text\n.p2align 2\n.globl " SYM(hs_switch) "\n" SYM(hs_switch) ":\n"
        "pushq %rbp\npushq %rbx\npushq %r12\npushq %r13\npushq %r14\npushq %r15\n"
        "movq %rsp, (%rdi)\nmovq %rsi, %rsp\n"
        "popq %r15\npopq %r14\npopq %r13\npopq %r12\npopq %rbx\npopq %rbp\nret\n");
enum { SAVED = 8, RETURN = 6 };
#endif

static U now(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec * 1000000000ul + t.tv_nsec;
}
static void ready(Thread *t) {
  t->next = 0;
  if (run_head) run_tail->next = t;
  else run_head = t;
  run_tail = t;
}
static void leave(P m, Thread *t);
static void wake(Thread *t) {
  if (t->state == ON_MVAR) leave(t->mvar, t);
  t->state = RUNNING;
  t->mvar = 0;
  ready(t);
}

// What the collector needs to know about threads. Those that have not finished
// are kept, others as long as something refers to them.
#define THREAD(i) ((Thread *)(THREADS + (i) * 256))
_Static_assert(sizeof(Thread) <= 256, "threads are this far apart");
static size_t thread_top;
static Vec free_threads;
static Thread *new_thread(void) {
  Thread *t;
  if (free_threads.n) t = (Thread *)free_threads.v[--free_threads.n];
  else {
    grow(&threadmem, (thread_top + 1) * 256);
    t = THREAD(thread_top++);
  }
  memset(t, 0, sizeof *t);
  return t;
}
static void mark_thread(W t) {
  size_t i = ((char *)t - THREADS) / 256;
  if (i < thread_top) THREAD(i)->marked = 1;
}
static void sweep_threads(void) {
  for (size_t i = 0; i < thread_top; i++) {
    Thread *t = THREAD(i);
    if (t->state == FINISHED && !t->marked && t != cur) t->state = -1, push(&free_threads, (W)t);
    t->marked = 0;
  }
}
static size_t stack_bytes(void) {
  char here;
  size_t n = 0;
  for (Thread *t = all; t; t = t->all_next)
    if (t == cur) n += t->stack + t->size - &here;
    else if (t->sp) n += t->stack + t->size - (char *)t->sp;
  return n;
}
static void ffi_roots(void);
static void roots(void) {
  char here;
  // Only for this once: finalizers may run Haskell code before `alloc` is done.
  char *from = scan_from ? scan_from : &here;
  void *frame = scan_from ? scan_from : __builtin_frame_address(0);
#if !defined __aarch64__ || defined __clang__
  if (scan_from) from -= 160;  // registers are saved below the frame pointer
#endif
  scan_from = 0;
  for (Thread *t = all; t; t = t->all_next)
    if (t == cur) pin_stack(from, frame, t->stack + t->size);
    else if (t->sp) pin_stack(t->sp, t->fp, t->stack + t->size);
  for (Thread *t = all; t; t = t->all_next) {
    visit((W *)&t->mvar), visit(&t->val), visit(&t->io);
    for (Msg *m = t->pending; m; m = m->next) visit(&m->exc);
  }
  for (int i = 0; i < 5; i++) visit(&exceptions[i]);
  ffi_roots();
}

// Stacks of finished threads are used again.
static char *spare[256];
static int spares;
static const size_t small_stack = 256ul << 20;
static char *new_stack(size_t size) {
  char *s = mmap(0, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (s == MAP_FAILED) die("cannot reserve a stack", 1);
  mprotect(s, 65536, PROT_NONE);
  return s;
}
static char *dead_stack;
static void drop_dead(void) {
  if (!dead_stack) return;
  if (spares < 256) {
    give_back(dead_stack + 65536, small_stack - 65536 - 65536);
    spare[spares++] = dead_stack;
  } else
    munmap(dead_stack, small_stack);
  dead_stack = 0;
}

static void switch_to(Thread *t) {
  if (t == cur) return;
  Thread *old = cur;
  int e = errno;
  cur = t;
  old->fp = __builtin_frame_address(0);
  hs_switch(&old->sp, t->sp);
  errno = e;
  drop_dead();
}

// Nobody can run again: tell the blocked threads.
static int any_finals(void);
static void deadlock(void) {
  int any = 0;
  // A finalizer may be what they wait for.
  if (any_finals()) {
    collect_now(1);
    if (run_head) return;
  }
  for (Thread *t = all; t; t = t->all_next) {
    W e = t->state == ON_MVAR ? exceptions[1] : t->state == ON_CHANGE ? exceptions[2] : 0;
    if (!e || t->doomed) continue;
    Msg *m = calloc(1, sizeof *m);
    m->exc = e;
    m->next = t->pending;
    t->pending = m;
    t->doomed = 1;
    wake(t);
    any = 1;
  }
  if (!any) die("<<deadlock>>", 1);
}
static W waiting_for_files;
// Wakes the threads that wait for a file which is ready by now. Waits for one of
// them, or as long as `d` says; says whether there are any.
static int look_at_files(struct timespec *d) {
  static struct pollfd *ps;
  static size_t room;
  size_t n = 0;
  for (Thread *t = all; t; t = t->all_next) {
    if (t->state != ON_FD) continue;
    if (n == room && !(ps = realloc(ps, (room = room ? 2 * room : 16) * sizeof *ps))) die("heap exhausted", 251);
    ps[n++] = (struct pollfd){t->fd, t->events, 0};
  }
  if (!n) return 0;
  W ms = d ? d->tv_sec * 1000 + (d->tv_nsec + 999999) / 1000000 : -1;
  if (poll(ps, n, ms > 1000000 ? 1000000 : ms) <= 0) return 1;
  size_t i = 0;
  for (Thread *t = all; t && i < n; t = t->all_next)
    if (t->state == ON_FD && ps[i++].revents) wake(t);
  return 1;
}
// Picks the next thread. The current one is queued somewhere already.
static void reschedule(void) {
  for (;;) {
    if (interrupted) interrupt();
    U t = 0, first_wake = ~0ul;
    int busy = 0;
    for (Thread *r = run_head; r && !busy; r = r->next) busy = r->state != ON_HOLE;
    for (Thread *s = all; s; s = s->all_next)
      if (s->state == ON_DELAY) {
        if (!t) t = now();
        if (s->wake <= t) wake(s), busy = 1;
        else if (s->wake < first_wake) first_wake = s->wake;
      }
    if (!busy && first_wake != ~0ul) {
      struct timespec d = {(first_wake - t) / 1000000000, (first_wake - t) % 1000000000};
      if (!look_at_files(&d)) nanosleep(&d, 0);
      continue;
    }
    if (!busy && look_at_files(0)) continue;
    if (busy && waiting_for_files) {
      // Not each time, as that would make switching slow.
      static U last;
      if (!t) t = now();
      if (t - last > 1000000) {
        struct timespec none = {0, 0};
        last = t;
        look_at_files(&none);
      }
    }
    if (!run_head) {
      deadlock();
      continue;
    }
    // Look again when the first sleeper wants to wake up.
    if (first_wake != ~0ul && first_wake - t < 10000000) {
      W us = (first_wake - t) / 1000 + 1;
      struct itimerval v = {{0, 10000}, {0, us}};
      setitimer(ITIMER_REAL, &v, 0);
    }
    Thread *n = run_head;
    run_head = n->next;
    if (!run_head) run_tail = 0;
    n->next = 0;
    switch_to(n);
    return;
  }
}
static void deliver(void) {
  Msg *m = cur->pending;
  if (!m) return;
  cur->pending = m->next;
  if (m->from && m->from->state == ON_THROW) wake(m->from);
  W exc = m->exc;
  free(m);
  hs_raise(exc, 0);
}
// Ctrl-C goes to the first thread, which it wakes up.
static void interrupt(void) {
  Msg *m = calloc(1, sizeof *m), **p = &first.pending;
  interrupted = 0;
  m->exc = exceptions[4];
  while (*p) p = &(*p)->next;
  *p = m;
  if (first.state != RUNNING && first.state != ON_HOLE && first.mask < 2) first.hit = 1, wake(&first);
}
static void preempt(void) {
  tick = 0;
  if (interrupted) interrupt();
  if (threads < 2) {
    if (cur->pending && !cur->mask) deliver();
    return;
  }
  ready(cur);
  reschedule();
  if (cur->pending && !cur->mask) deliver();
}
W hs_yield(void) {
  preempt();
  return 0;
}
// Waits in some state; an exception may end the wait. One that comes after the wait is
// over, but before this thread runs, is not for a masked thread: it has what it waited for.
static void block(W state) {
  if (cur->pending && cur->mask < 2) deliver();
  cur->hit = 0;
  cur->state = state;
  reschedule();
  if (cur->pending && (!cur->mask || cur->hit || cur->doomed)) {
    cur->doomed = 0;
    deliver();
  }
}
// Lets other threads run until something can be read or written. An exception
// may end this, unless `quiet`.
static void await_fd(int fd, int events, int quiet) {
  if (threads < 2) return;
  for (;;) {
    struct pollfd p = {fd, events, 0};
    if (poll(&p, 1, 0) != 0) return;
    cur->fd = fd, cur->events = events;
    waiting_for_files++;
    if (quiet) cur->state = ON_FD, reschedule();
    else {
      if (cur->pending && cur->mask < 2) waiting_for_files--, deliver();
      cur->state = ON_FD;
      reschedule();
    }
    waiting_for_files--;
    if (!quiet && cur->pending && cur->mask < 2) deliver();
  }
}
W hs_wait_fd(W fd, W events) {
  if (threads < 2) {
    struct pollfd p = {fd, events, 0};
    while (poll(&p, 1, -1) < 0 && errno == EINTR)
      if (interrupted) preempt();
    return 0;
  }
  await_fd(fd, events, 0);
  return 0;
}
// For those that wait for a file that was closed: they look at it again.
W hs_fd_closed(W fd) {
  for (Thread *t = all; t; t = t->all_next)
    if (t->state == ON_FD && t->fd == fd) wake(t);
  return 0;
}
static void on_tick(int sig) {
  tick = 1;
  stop_allocation();
}

static void unlink_thread(Thread *t) {
  if (t->all_prev) t->all_prev->all_next = t->all_next;
  else all = t->all_next;
  if (t->all_next) t->all_next->all_prev = t->all_prev;
}
static void finish(void) {
  cur->state = FINISHED;
  cur->sp = 0;
  while (cur->pending) {
    if (cur->pending->from && cur->pending->from->state == ON_THROW) wake(cur->pending->from);
    Msg *m = cur->pending;
    cur->pending = m->next;
    free(m);
  }
  cur->io = cur->val = 0;
  unlink_thread(cur);
  if (!--threads || threads == 1) {
    struct itimerval off = {0};
    setitimer(ITIMER_REAL, &off, 0);
  }
  Thread *me = cur;
  dead_stack = me->stack;
  reschedule();
}
static void thread_main(void) {
  drop_dead();
  if (cur->pending && !cur->mask) deliver();
  hs_enter_apply1(cur->io, 0);
  finish();
}
W hs_fork(W io) {
  Thread *t = new_thread();
  t->id = ++ids;
  t->io = io;
  t->mask = cur->mask;
  t->size = small_stack;
  t->stack = spares ? spare[--spares] : new_stack(small_stack);
  void **sp = (void **)(t->stack + t->size) - SAVED - 2;
  memset(sp, 0, (SAVED + 2) * 8);
  sp[RETURN] = (void *)thread_main;
  t->sp = sp;
  t->all_next = all, all->all_prev = t, all = t;
  if (++threads == 2) {
    struct sigaction sa = {.sa_handler = on_tick, .sa_flags = SA_RESTART | SA_ONSTACK};
    sigaction(SIGALRM, &sa, 0);
    struct itimerval every = {{0, 10000}, {0, 10000}};
    setitimer(ITIMER_REAL, &every, 0);
  }
  ready(t);
  return (W)t;
}
W hs_my_thread(void) { return (W)cur; }
W hs_thread_id(Thread *t) { return t->id; }
// 0 running, 1 finished, 2 died, 3 on an MVar, 4 on a black hole, 5 throwing, 6 STM
W hs_thread_status(Thread *t) {
  static const char codes[] = {0, 3, 3, 5, 4, 6, 3, 1};
  return t->state == FINISHED && t->died ? 2 : codes[t->state];
}
W hs_thread_died(void) { return cur->died = 1; }
W hs_delay(W us) {
  if (us < 0) us = 0;
  cur->wake = now() + (U)us * 1000;
  block(ON_DELAY);
  return 0;
}
W hs_get_mask(void) { return cur->mask; }
W hs_set_mask(W m) {
  W old = cur->mask;
  cur->mask = m;
  if (!m && cur->pending) deliver();
  return old;
}
W hs_throw_to(Thread *t, W exc) {
  if (t == cur) hs_raise(exc, 0);
  if (t->state == FINISHED) return 0;
  Msg *m = calloc(1, sizeof *m), **p = &t->pending;
  m->exc = exc;
  while (*p) p = &(*p)->next;
  *p = m;
  int waits = t->state != RUNNING && t->state != ON_HOLE;
  if (waits && t->mask < 2) {
    t->hit = 1;
    wake(t);
  } else if (t->mask) {
    m->from = cur;
    block(ON_THROW);
  }
  return 0;
}

// An MVar: header, value or 0, first and last waiting thread (linked by `next`).
enum { TAKE, READ, PUT };
W hs_new_mvar(void) {
  P m = alloc(4);
  m[0] = header(CON, 3, 0), m[1] = 0, m[2] = 0, m[3] = 0;
  return (W)m;
}
static void enqueue(P m, W op, W val) {
  cur->mvar = m, cur->op = op, cur->val = val, cur->next = 0;
  if (op == READ) {
    cur->next = (Thread *)m[2];
    if (!m[2]) m[3] = (W)cur;
    m[2] = (W)cur;
  } else {
    if (m[2]) ((Thread *)m[3])->next = cur;
    else m[2] = (W)cur;
    m[3] = (W)cur;
  }
}
static void leave(P m, Thread *t) {
  Thread *p = 0, *x = (Thread *)m[2];
  while (x && x != t) p = x, x = x->next;
  if (!x) return;
  if (p) p->next = x->next;
  else m[2] = (W)x->next;
  if (m[3] == (W)x) m[3] = (W)p;
  x->next = 0;
}
static Thread *dequeue(P m) {
  Thread *t = (Thread *)m[2];
  if (t) leave(m, t);
  return t;
}
static W wait_on(P m, W op, W val) {
  if (cur->pending && cur->mask < 2) deliver();
  enqueue(m, op, val);
  block(ON_MVAR);
  return cur->val;
}
W hs_take_mvar(P m) {
  W v = m[1];
  if (!v) return wait_on(m, TAKE, 0);
  Thread *t = dequeue(m);
  m[1] = t ? t->val : 0;
  if (!young(m)) hs_write(&m[1]);
  if (t) wake(t);
  return v;
}
W hs_read_mvar(P m) { return m[1] ? m[1] : wait_on(m, READ, 0); }
static void fill(P m, W v) {
  Thread *t;
  while ((t = dequeue(m))) {
    t->val = v;
    W op = t->op;
    wake(t);
    if (op == TAKE) return;
  }
  m[1] = v;
  if (!young(m)) hs_write(&m[1]);
}
W hs_put_mvar(P m, W v) {
  if (m[1]) wait_on(m, PUT, v);
  else fill(m, v);
  return 0;
}
W hs_try_put_mvar(P m, W v) {
  if (m[1]) return 0;
  fill(m, v);
  return 1;
}
W hs_mvar_full(P m) { return m[1] != 0; }
// While held, no other thread runs unless this one waits.
W hs_hold(W on) {
  held = on;
  return 0;
}
// STM: one transaction at a time. One that has to wait sleeps until another
// one that wrote something commits.
static Thread *stm;
W hs_stm_lock(void) {
  while (stm) hs_yield();
  stm = cur;
  return 0;
}
W hs_stm_unlock(W changed, W wait) {
  stm = 0;
  if (changed)
    for (Thread *t = all; t; t = t->all_next)
      if (t->state == ON_CHANGE) wake(t);
  if (wait) block(ON_CHANGE);
  return 0;
}
W hs_set_exception(W i, W e) {
  exceptions[i] = e;
  return 0;
}

// A thunk that is being evaluated already, by this thread or another one.
W hs_loop(W p) {
  while (is_hole(p)) {
    int others = 0;
    for (Thread *t = all; t; t = t->all_next)
      others |= t != cur && ((t->state == RUNNING) || t->state == ON_DELAY || t->state == ON_FD);
    if (!others) hs_raise(exceptions[0], 0);
    cur->state = ON_HOLE;
    ready(cur);
    reschedule();
    cur->state = RUNNING;
    if (cur->pending && !cur->mask) deliver();
  }
  return hs_enter_eval(p);
}
// A thunk whose evaluation was abandoned raises the same exception again.
static void poison(P p, W exc) {
  W n = (*p >> 8 & 0xfff) + (*p >> 20 & 0x7ff);
  p[1] = (W)hs_reraise;
  p[2] = exc;
  for (W i = 1; i < n; i++) p[2 + i] = 0;
  p[0] = header(THUNK, n ? n : 1, 0);
  if (region(p) - 1 > 5) push(&constants, (W)&p[2]);
  if (!young(p)) hs_write(&p[2]);
}
// Can it be read? Stacks have old words that point anywhere.
static int on_heap(U w) {
  U r = region(w);
  if (r == 1) return (char *)w < YOUNG + young_blocks * BLOCK;
  return (r == 2 || r == 3) && (char *)w < OLD + old_blocks * BLOCK && state[old_block(w)] == USED;
}
W hs_raise(W exc, W self) {
#ifdef SHSC_REPL
  char *from = live_data, *to = live_top;
#else
  char *from = data_start, *to = data_end;
#endif
  Frame *f = top;
  if (!f) {
    if (cur == &first) die("uncaught exception", 1);
    finish();
  }
  if (self) poison((P)self, exc);
  jmp_buf regs;
  _setjmp(regs);
  // Every thunk under evaluation is somewhere on the stack up to the handler.
  for (P s = (P)((U)__builtin_frame_address(0) & ~7ul) - sizeof regs / 8 - 8; s < (P)f; s++) {
    U w = *s;
    if (w & 7) continue;
    if (!(w >= (U)from && w < (U)to) && !on_heap(w)) continue;
    if (is_hole(w)) poison((P)w, exc);
  }
  f->exc = exc;
  top = f->prev;
  _longjmp(f->buf, 1);
}
W hs_catch(W io, W handler) {
  Frame f;
  f.prev = top;
  f.mask = cur->mask;
  // Not in a register: the collector cannot see those in `f.buf`.
  f.handler = handler;
  if (_setjmp(f.buf)) {
    // Handlers run with asynchronous exceptions masked.
    if (!f.mask) cur->mask = 1;
    else cur->mask = f.mask;
    W r = hs_enter_apply2(*(volatile W *)&f.handler, f.exc, 0);
    if (!f.mask) hs_set_mask(0);
    return r;
  }
  top = &f;
  W r = hs_enter_apply1(io, 0);
  top = f.prev;
  return r;
}

// ----- big integers: sign and size in the second word, then the digits -----

typedef struct {
  W head, len;
  U d[];
} Big;

static Big *big_new(W n) {
  Big *b = (Big *)alloc_bytes(n + 2);
  b->len = n;
  return b;
}
static W size(const Big *b) { return b->len < 0 ? -b->len : b->len; }
static W done(Big *b, int neg) {
  W n = size(b);
  while (n && !b->d[n - 1]) n--;
  b->len = neg ? -n : n;
  return (W)b;
}
// The words of the size of a number as a byte array, and back.
W hs_big_limbs(Big *b) {
  W n = size(b);
  P p = (P)hs_new_raw(8 * n);
  memcpy(p + 2, b->d, 8 * n);
  return (W)p;
}
W hs_big_from_limbs(P p, W neg) {
  W n = p[1] / 8;
  Big *b = big_new(n);
  memcpy(b->d, p + 2, 8 * n);
  return done(b, neg);
}
W hs_big_negative(Big *b) { return b->len < 0; }
W hs_big_from_int(W x) {
  Big *b = big_new(1);
  b->d[0] = x < 0 ? -(U)x : (U)x;
  return done(b, x < 0);
}
W hs_big_from_word(W x) {
  Big *b = big_new(1);
  b->d[0] = x;
  return done(b, 0);
}
W hs_big_from_hex(const char *s) {
  W n = strlen(s);
  Big *b = big_new((n + 15) / 16);
  memset(b->d, 0, b->len * 8);
  for (W i = 0; i < n; i++) {
    char c = s[n - 1 - i];
    U v = c <= '9' ? c - '0' : (c | 32) - 'a' + 10;
    b->d[i / 16] |= v << (i % 16 * 4);
  }
  return done(b, 0);
}
W hs_big_from_double(double x) {
  int e;
  double m = frexp(fabs(x), &e);
  if (!(fabs(x) >= 1) || !isfinite(x)) return hs_big_from_int(0);
  U v = (U)ldexp(m, 53);
  e -= 53;
  if (e < 0) v >>= -e, e = 0;
  Big *b = big_new(e / 64 + 2);
  memset(b->d, 0, b->len * 8);
  b->d[e / 64] = v << (e % 64);
  if (e % 64) b->d[e / 64 + 1] = v >> (64 - e % 64);
  return done(b, x < 0);
}
W hs_big_to_int(Big *b) { return !b->len ? 0 : b->len < 0 ? -b->d[0] : b->d[0]; }
double hs_big_to_double(Big *b) {
  W n = size(b);
  if (!n) return 0;
  int z = __builtin_clzl(b->d[n - 1]);
  U hi = b->d[n - 1] << z, rest = 0;
  if (n > 1) {
    if (z) hi |= b->d[n - 2] >> (64 - z);
    rest = b->d[n - 2] << z;
    for (W i = 0; i < n - 2; i++) rest |= b->d[i];
  }
  if (rest) hi |= 1;
  W e = (n - 1) * 64 - z;
  double r = e > 2000 ? INFINITY : ldexp((double)hi, e);
  return b->len < 0 ? -r : r;
}
W hs_big_fits(Big *b) {
  if (!b->len) return 1;
  if (size(b) > 1) return 0;
  return b->len < 0 ? b->d[0] <= 1ul << 63 : b->d[0] < 1ul << 63;
}
static int cmp_abs(const Big *a, const Big *b) {
  W n = size(a), m = size(b);
  if (n != m) return n < m ? -1 : 1;
  while (n--)
    if (a->d[n] != b->d[n]) return a->d[n] < b->d[n] ? -1 : 1;
  return 0;
}
W hs_big_cmp(Big *a, Big *b) {
  int s = a->len < 0, t = b->len < 0;
  if (s != t) return s ? -1 : 1;
  int c = cmp_abs(a, b);
  return s ? -c : c;
}
static W add(Big *a, Big *b, int flip) {
  int s = a->len < 0, t = (b->len < 0) ^ flip;
  if (size(a) < size(b)) {
    Big *x = a;
    a = b, b = x;
    int y = s;
    s = t, t = y;
  }
  W n = size(a), m = size(b);
  if (s == t) {
    Big *r = big_new(n + 1);
    unsigned long c = 0;
    for (W i = 0; i < n; i++) {
      UU x = (UU)a->d[i] + (i < m ? b->d[i] : 0) + c;
      r->d[i] = x, c = x >> 64;
    }
    r->d[n] = c;
    return done(r, s);
  }
  if (n == m && cmp_abs(a, b) < 0) {
    Big *x = a;
    a = b, b = x;
    s = t;
  }
  Big *r = big_new(n);
  U c = 0;
  for (W i = 0; i < n; i++) {
    UU x = (UU)a->d[i] - (i < m ? b->d[i] : 0) - c;
    r->d[i] = x, c = (x >> 64) & 1;
  }
  return done(r, s);
}
W hs_big_add(Big *a, Big *b) { return add(a, b, 0); }
W hs_big_sub(Big *a, Big *b) { return add(a, b, 1); }

static void mul_small(U *r, const U *a, W n, const U *b, W m) {
  memset(r, 0, (n + m) * 8);
  for (W i = 0; i < n; i++) {
    U c = 0;
    for (W j = 0; j < m; j++) {
      UU x = (UU)a[i] * b[j] + r[i + j] + c;
      r[i + j] = x, c = x >> 64;
    }
    r[i + m] = c;
  }
}
static U add_to(U *r, const U *a, W n) {
  U c = 0;
  for (W i = 0; i < n; i++) {
    UU x = (UU)r[i] + a[i] + c;
    r[i] = x, c = x >> 64;
  }
  return c;
}
static U sub_from(U *r, const U *a, W n) {
  U c = 0;
  for (W i = 0; i < n; i++) {
    UU x = (UU)r[i] - a[i] - c;
    r[i] = x, c = (x >> 64) & 1;
  }
  return c;
}
// r[2n] = a[n] * b[n], Karatsuba for long numbers; t is scratch of 4n + 128 words.
static void mul_n(U *r, const U *a, const U *b, W n, U *t) {
  if (n < 40) return mul_small(r, a, n, b, n);
  W h = n / 2, k = n - h;
  mul_n(r, a, b, h, t);
  mul_n(r + 2 * h, a + h, b + h, k, t);
  // (a0 + a1) * (b0 + b1), each sum has k + 1 words
  U *x = t, *y = t + k + 1, *z = t + 2 * k + 2;
  memcpy(x, a + h, k * 8), memcpy(y, b + h, k * 8);
  U c = add_to(x, a, h);
  for (W i = h; i < k; i++) x[i] += c, c = x[i] < c;
  x[k] = c;
  c = add_to(y, b, h);
  for (W i = h; i < k; i++) y[i] += c, c = y[i] < c;
  y[k] = c;
  mul_n(z, x, y, k + 1, z + 2 * k + 2);
  c = sub_from(z, r, 2 * h);
  for (W i = 2 * h; c && i < 2 * k + 2; i++) c = z[i] < 1, z[i]--;
  c = sub_from(z, r + 2 * h, 2 * k);
  for (W i = 2 * k; c && i < 2 * k + 2; i++) c = z[i] < 1, z[i]--;
  W len = 2 * k + 2;
  while (len && !z[len - 1]) len--;
  c = add_to(r + h, z, len);
  for (W i = h + len; c && i < 2 * n; i++) r[i] += c, c = r[i] < c;
}
W hs_big_mul(Big *a, Big *b) {
  if (size(a) < size(b)) {
    Big *x = a;
    a = b, b = x;
  }
  W n = size(a), m = size(b);
  Big *r = big_new(n + m);
  if (m < 40)
    mul_small(r->d, b->d, m, a->d, n);
  else {
    // Slices of the longer number as long as the shorter one.
    U *t = malloc((6 * m + 400) * 8), *x = t + 4 * m + 200, *last = malloc(m * 8);
    memset(r->d, 0, (n + m) * 8);
    for (W i = 0; i < n; i += m) {
      const U *s = a->d + i;
      W k = n - i < m ? n - i : m;
      if (k < m) memset(last, 0, m * 8), memcpy(last, s, k * 8), s = last;
      mul_n(x, s, b->d, m, t);
      U c = add_to(r->d + i, x, k + m);
      for (W j = i + k + m; c && j < n + m; j++) r->d[j] += c, c = r->d[j] < c;
    }
    free(t), free(last);
  }
  return done(r, (a->len < 0) ^ (b->len < 0));
}
// Division of two digits by one, with multiplications: Moeller and Granlund,
// "Improved division by invariant integers". `d` has its top bit set and `v` is
// (2^128 - 1) / d - 2^64.
static U inverse(U d) {
  U v0 = 0x7fd00 / (d >> 55), d40 = (d >> 24) + 1;
  U v1 = (v0 << 11) - (v0 * v0 * d40 >> 40) - 1;
  U v2 = (v1 << 13) + (v1 * ((1ul << 60) - v1 * d40) >> 47);
  U e = (v2 >> 1 & -(d & 1)) - v2 * ((d >> 1) + (d & 1));
  U v3 = (v2 << 31) + ((U)((UU)v2 * e >> 64) >> 1);
  return v3 - (U)((UU)v3 * d + d >> 64) - d;
}
static inline U div_two(U hi, U lo, U d, U v, U *rest) {
  UU q = (UU)hi * v + ((UU)(hi + 1) << 64 | lo);
  U n = q >> 64, r = lo - n * d;
  if (r > (U)q) n--, r += d;
  if (__builtin_expect(r >= d, 0)) n++, r -= d;
  *rest = r;
  return n;
}
// q may be 0 or a.
static U div_word(U *q, const U *a, W n, U d) {
  if (!n) return 0;
  int z = __builtin_clzl(d);
  d <<= z;
  U v = inverse(d), r = z ? a[n - 1] >> (64 - z) : 0;
  while (n--) {
    U x = a[n] << z | (z && n ? a[n - 1] >> (64 - z) : 0), k = div_two(r, x, d, v, &r);
    if (q) q[n] = k;
  }
  return r >> z;
}
// Knuth's algorithm D. r gets the remainder in m words, q has n - m + 1.
static void divide(U *q, U *r, const U *a, W n, const U *b, W m) {
  int z = __builtin_clzl(b[m - 1]);
  U few[64], *u = n + m + 1 <= 64 ? few : malloc((n + m + 1) * 8), *v = u + n + 1;
  u[n] = z ? a[n - 1] >> (64 - z) : 0;
  for (W i = n - 1; i >= 0; i--) u[i] = a[i] << z | (z && i ? a[i - 1] >> (64 - z) : 0);
  for (W i = m - 1; i >= 0; i--) v[i] = b[i] << z | (z && i ? b[i - 1] >> (64 - z) : 0);
  U top_v = v[m - 1], next_v = v[m - 2], inv = inverse(top_v);
  for (W j = n - m; j >= 0; j--) {
    U qh, rh;
    int over = 0;  // rh has a 65th bit
    if (u[j + m] >= top_v) {
      qh = ~0ul, rh = u[j + m - 1] + top_v;
      over = rh < top_v || u[j + m] > top_v;
    } else
      qh = div_two(u[j + m], u[j + m - 1], top_v, inv, &rh);
    while (!over && (UU)qh * next_v > ((UU)rh << 64 | u[j + m - 2])) qh--, rh += top_v, over = rh < top_v;
    U c = 0, k = 0;
    for (W i = 0; i < m; i++) {
      UU p = (UU)qh * v[i] + k;
      k = p >> 64;
      UU s = (UU)u[i + j] - (U)p - c;
      u[i + j] = s, c = (s >> 64) & 1;
    }
    UU s = (UU)u[j + m] - k - c;
    u[j + m] = s;
    if (s >> 64) {
      qh--;
      u[j + m] += add_to(u + j, v, m);
    }
    if (q) q[j] = qh;
  }
  if (r)
    for (W i = 0; i < m; i++) r[i] = u[i] >> z | (z ? u[i + 1] << (64 - z) : 0);
  if (u != few) free(u);
}
W hs_big_quot(Big *a, Big *b) {
  W n = size(a), m = size(b);
  if (cmp_abs(a, b) < 0) return hs_big_from_int(0);
  Big *q = big_new(n - m + 1);
  if (m == 1)
    div_word(q->d, a->d, n, b->d[0]);
  else
    divide(q->d, 0, a->d, n, b->d, m);
  return done(q, (a->len < 0) ^ (b->len < 0));
}
W hs_big_rem(Big *a, Big *b) {
  W n = size(a), m = size(b);
  if (cmp_abs(a, b) < 0) return (W)a;
  Big *r = big_new(m);
  if (m == 1)
    r->d[0] = div_word(0, a->d, n, b->d[0]);
  else
    divide(0, r->d, a->d, n, b->d, m);
  return done(r, a->len < 0);
}
// The greatest common divisor of two numbers that are not negative, by Lehmer's
// algorithm (Knuth 4.5.2 L): the first 62 bits of both tell what the next divisions
// give, so that the numbers themselves change once for many of them.
W hs_big_gcd(Big *a, Big *b) {
  W n = size(a), m = size(b), most = n > m ? n : m;
  U few[64], *mem = 2 * most <= 64 ? few : malloc(2 * most * 8), *x = mem, *y = mem + most, *t;
  memcpy(x, a->d, n * 8);
  memcpy(y, b->d, m * 8);
  for (;;) {
    W i = n - 1;
    if (n == m)
      while (i > 0 && x[i] == y[i]) i--;
    if (n < m || n == m && n && x[i] < y[i]) {
      W k = n;
      n = m, m = k;
      t = x, x = y, y = t;
    }
    if (m < 2) break;
    __int128 p = 1, q = 0, r = 0, s = 1;
    if (n - m < 2) {
      int z = __builtin_clzl(x[n - 1]);
      U y1 = n == m ? y[n - 1] : 0, y2 = y[n - 2];
      W xh = (z ? x[n - 1] << z | x[n - 2] >> (64 - z) : x[n - 1]) >> 2, yh = (z ? y1 << z | y2 >> (64 - z) : y1) >> 2;
      W A = 1, B = 0, C = 0, D = 1;
      while (yh + C && yh + D) {
        W k = (xh + A) / (yh + C), v;
        if (k != (xh + B) / (yh + D)) break;
        v = A - k * C, A = C, C = v;
        v = B - k * D, B = D, D = v;
        v = xh - k * yh, xh = yh, yh = v;
      }
      p = A, q = B, r = C, s = D;
    }
    if (!q) {
      divide(0, x, x, n, y, m);
      n = m;
    } else {
      __int128 c = 0, d = 0;
      for (W i = 0; i < n; i++) {
        __int128 u = x[i], v = i < m ? y[i] : 0;
        c += p * u + q * v, d += r * u + s * v;
        x[i] = c, y[i] = d;
        c >>= 64, d >>= 64;
      }
      m = n;
    }
    while (n && !x[n - 1]) n--;
    while (m && !y[m - 1]) m--;
  }
  if (m) {
    U u = y[0], v = div_word(0, x, n, u);
    while (v) {
      U w = u % v;
      u = v, v = w;
    }
    x[0] = u, n = 1;
  }
  Big *g = big_new(n);
  memcpy(g->d, x, n * 8);
  if (mem != few) free(mem);
  return done(g, 0);
}
// Digit i in two's complement; *c starts as 1.
static U twos(const Big *b, W i, U *c) {
  U x = i < size(b) ? b->d[i] : 0;
  if (b->len >= 0) return x;
  x = ~x + *c;
  *c = *c && !x;
  return x;
}
static W bitwise(Big *a, Big *b, int op) {
  W n = (size(a) > size(b) ? size(a) : size(b)) + 1;
  Big *r = big_new(n);
  U c = 1, d = 1;
  for (W i = 0; i < n; i++) {
    U x = twos(a, i, &c), y = twos(b, i, &d);
    r->d[i] = op == 0 ? x & y : op == 1 ? x | y : x ^ y;
  }
  int neg = r->d[n - 1] >> 63;
  if (neg) {
    U e = 1;
    for (W i = 0; i < n; i++) r->d[i] = ~r->d[i] + e, e = e && !r->d[i];
  }
  return done(r, neg);
}
W hs_big_and(Big *a, Big *b) { return bitwise(a, b, 0); }
W hs_big_or(Big *a, Big *b) { return bitwise(a, b, 1); }
W hs_big_xor(Big *a, Big *b) { return bitwise(a, b, 2); }
W hs_big_shr(Big *, W);
W hs_big_shl(Big *a, W k) {
  if (k < 0) return hs_big_shr(a, -k);
  W n = size(a), w = k / 64, z = k % 64;
  Big *r = big_new(n + w + 1);
  memset(r->d, 0, r->len * 8);
  for (W i = 0; i < n; i++) {
    r->d[i + w] |= a->d[i] << z;
    if (z) r->d[i + w + 1] = a->d[i] >> (64 - z);
  }
  return done(r, a->len < 0);
}
W hs_big_shr(Big *a, W k) {
  if (k < 0) return hs_big_shl(a, -k);
  W n = size(a), w = k / 64, z = k % 64;
  int neg = a->len < 0, lost = 0;
  if (w >= n) return hs_big_from_int(neg ? -1 : 0);
  Big *r = big_new(n - w + 1);
  for (W i = 0; i < w; i++) lost |= a->d[i] != 0;
  if (z) lost |= a->d[w] << (64 - z) != 0;
  for (W i = w; i < n; i++) r->d[i - w] = a->d[i] >> z | (z && i + 1 < n ? a->d[i + 1] << (64 - z) : 0);
  r->d[n - w] = 0;
  // Rounds down.
  if (neg && lost)
    for (W i = 0; !++r->d[i]; i++) {}
  return done(r, neg);
}
#define TEN19 10000000000000000000ul
W hs_big_show(Big *b) {
  W n = size(b);
  W max = n * 20 + 2;
  P bytes = (P)hs_new_bytes(max + 1);
  char *s = (char *)(bytes + 2), *p = s + max;
  U *t = malloc(n * 8 + 8);
  memcpy(t, b->d, n * 8);
  *p = 0;
  if (!n) *--p = '0';
  while (n) {
    U r = div_word(t, t, n, TEN19);
    while (n && !t[n - 1]) n--;
    for (int i = 0; i < 19 && (n || r); i++) *--p = '0' + r % 10, r /= 10;
  }
  if (b->len < 0) *--p = '-';
  free(t);
  memmove(s, p, s + max + 1 - p);
  return (W)bytes;
}

// ----- floating point text -----

// Fewest digits that read back as the same number.
static int shortest(double x, int single, char *out) {
  char buf[40];
  int small = single ? x < 0x1p-126 : x < 0x1p-1022;
  int most = single ? 9 : 17;
  for (int p = small ? 1 : most - 2 - single; p <= most; p++) {
    snprintf(buf, sizeof buf, "%.*e", p - 1, x);
    if (single ? strtof(buf, 0) == (float)x : strtod(buf, 0) == x) break;
  }
  int n = 0;
  char *e = strchr(buf, 'e');
  for (char *c = buf; c < e; c++)
    if (*c != '.') out[n++] = *c;
  while (n > 1 && out[n - 1] == '0') n--;
  out[n] = 0;
  return atoi(e + 1) + 1;
}
static W digits(double x, int single) {
  P bytes = (P)hs_new_bytes(32);
  shortest(x, single, (char *)(bytes + 2));
  return (W)bytes;
}
W hs_double_digits(double x) { return digits(x, 0); }
W hs_float_digits(double x) { return digits(x, 1); }
W hs_double_exp(double x) { char b[40]; return shortest(x, 0, b); }
W hs_float_exp(double x) { char b[40]; return shortest(x, 1, b); }
double hs_read_double(P bytes) { return strtod((char *)(bytes + 2), 0); }

// ----- files -----

enum { CLOSED = -2, WRONG = -3, SEMI = -4 };
typedef struct File {
  int fd, state, mode;
  int can_read, can_write;
  W back; // looked-ahead character or -2
  int back_len;  // and how many bytes it has
  int enc, crlf_in, crlf_out;  // see `encode`
  int named, mark_in, mark_out;  // encoding as it was set, and whether its mark is still to come
  int busy;  // a thread waits until it can write this
  dev_t dev;
  ino_t ino;
  struct File *others;  // open files, for `locked`
  unsigned pos, len, out, from;
  unsigned char in[8192], buf[8192];
} File;
static File std[3], *open_files;
static W default_enc;

// ----- what a program has seen of the world -----

// The compiler keeps what splices give, and has to know what else that depends on: the
// files that were read, or anything at all, like the time or the environment. Compiled
// code sets `hs_outside` before it calls a C function that is not known to be harmless.
char hs_outside;
static char *looked;  // names of files, each with a newline behind
static size_t looked_len;
static void look(const char *name) {
  size_t n = strlen(name);
  for (size_t i = 0; i < n; i++)
    if (name[i] < ' ' || name[i] > '~') hs_outside = 1;
  if (!strncmp(name, "/proc/", 6) || !strncmp(name, "/sys/", 5) || !strncmp(name, "/dev/", 5)) hs_outside = 1;
  char *to = hs_outside ? 0 : realloc(looked, looked_len + n + 2);
  if (!to) {
    hs_outside = 1;
    return;
  }
  looked = to;
  memcpy(looked + looked_len, name, n);
  looked_len += n;
  looked[looked_len++] = '\n', looked[looked_len] = 0;
}
// 1 forgets all so far. Otherwise the names, or 0 if there was something else.
W hs_looked_at(W start) {
  if (start) hs_outside = 0, looked_len = 0;
  if (hs_outside || threads > 1) return 0;
  return (W)(looked_len ? looked : "");
}
// Before reading or writing. The standard files belong to someone else.
static void standard(File *f) {
  if (f->fd <= 2) hs_outside = 1;
}

static W put_out(File *f) {
  unsigned at = 0;
  if (f->out) standard(f);
  while (f->busy) cur->wake = now() + 1000000, cur->state = ON_DELAY, reschedule();
  while (at < f->out) {
    size_t most = f->out - at;
    if (threads > 1) {
      f->busy = 1;
      await_fd(f->fd, POLLOUT, 1);
      f->busy = 0;
      // A pipe that is ready has at least so much room.
      if (most > 4096) most = 4096;
    }
    ssize_t n = write(f->fd, f->buf + at, most);
    if (n < 0) {
      if (errno == EINTR || errno == EAGAIN) continue;
      f->out = 0;
      return WRONG;
    }
    at += n;
  }
  f->out = 0;
  return 0;
}
// What a handle that is open both ways has read ahead is given back.
static void unread(File *f) {
  int n = f->len - f->pos + (f->back != -2 ? f->back_len : 0);
  if (n) lseek(f->fd, -n, SEEK_CUR);
  f->pos = f->len = 0, f->back = -2;
}
enum { UTF8, CHAR8, UTF16LE, UTF16BE, UTF32LE, UTF32BE };
static inline int utf8(unsigned char *b, W c) {
  if (c < 0x80) return b[0] = c, 1;
  if (c < 0x800) return b[0] = 0xc0 | c >> 6, b[1] = 0x80 | (c & 63), 2;
  if (c < 0x10000) return b[0] = 0xe0 | c >> 12, b[1] = 0x80 | (c >> 6 & 63), b[2] = 0x80 | (c & 63), 3;
  b[0] = 0xf0 | c >> 18, b[1] = 0x80 | (c >> 12 & 63), b[2] = 0x80 | (c >> 6 & 63), b[3] = 0x80 | (c & 63);
  return 4;
}
static int unit(unsigned char *b, W v, int n, int big) {
  for (int i = 0; i < n; i++) b[i] = v >> 8 * (big ? n - 1 - i : i);
  return n;
}
// Bytes of a character as the handle writes it, at most 12 with a mark.
static __attribute__((noinline)) int encode(File *f, unsigned char *b, W c) {
  int n = 0;
  if (f->mark_out) {
    f->mark_out = 0;
    n = encode(f, b, 0xfeff);
    return n + encode(f, b + n, c);
  }
  if (c == '\n' && f->crlf_out) {
    f->crlf_out = 0;
    n = encode(f, b, '\r');
    f->crlf_out = 1;
    b += n;
  }
  switch (f->enc) {
  case UTF8: return n + utf8(b, c);
  case CHAR8: return b[0] = c, n + 1;
  case UTF16LE:
  case UTF16BE: {
    int big = f->enc == UTF16BE;
    if (c < 0x10000) return n + unit(b, c, 2, big);
    c -= 0x10000;
    return unit(b, 0xd800 | c >> 10, 2, big), unit(b + 2, 0xdc00 | (c & 0x3ff), 2, big), n + 4;
  }
  default: return n + unit(b, c, 4, f->enc == UTF32BE);
  }
}
static inline int put_char(File *f, unsigned char *b, W c) {
  return __builtin_expect(f->enc | f->crlf_out | f->mark_out, 0) ? encode(f, b, c) : utf8(b, c);
}
W hs_putc(File *f, W c) {
  if (f->state) return f->state;
  if (!f->can_write) return WRONG;
  if (f->can_read) unread(f);
  if (f->out + 16 > sizeof f->buf && put_out(f)) return WRONG;
  f->out += put_char(f, f->buf + f->out, c);
  if (f->mode == 0 || (f->mode == 1 && c == '\n')) return put_out(f);
  return 0;
}
// Text on its way to a file, while the program still computes it.
typedef struct Out {
  File *f;
  struct Out *next;
  W n, bad;
  unsigned char b[4000];
} Out;
static Out *outs;
W hs_out_begin(File *f) {
  Out *o = outs;
  if (o) outs = o->next;
  else o = malloc(sizeof *o);
  o->f = f, o->next = 0, o->n = 0;
  o->bad = f->state ? f->state : f->can_write ? 0 : WRONG;
  return (W)o;
}
static void commit(Out *o, int flush) {
  File *f = o->f;
  if (f->state) o->bad = f->state;
  if (!o->bad) {
    if (f->can_read) unread(f);
    if (f->out + o->n > sizeof f->buf) o->bad = put_out(f);
    memcpy(f->buf + f->out, o->b, o->n);
    f->out += o->n;
    if (flush && !o->bad) o->bad = put_out(f);
  }
  o->n = 0;
}
W hs_out_char(Out *o, W c) {
  o->n += put_char(o->f, o->b + o->n, c);
  if (o->n > sizeof o->b - 16 || o->f->mode == 0 || (c == '\n' && o->f->mode == 1)) commit(o, o->f->mode < 2);
  return 0;
}
W hs_out_end(Out *o) {
  commit(o, o->f->mode == 0);
  W r = o->bad;
  o->next = outs, outs = o;
  return r;
}
static int byte(File *f) {
  if (f->pos == f->len) {
    ssize_t n;
    // Commands and the program's input share stdin when it is not a terminal.
    size_t most = serving && f->fd == 0 && f->mode == 2 ? 1 : sizeof f->in;
    standard(f);
    await_fd(f->fd, POLLIN, 0);
    while ((n = read(f->fd, f->in, most)) < 0 && errno == EINTR)
      if (interrupted) preempt();
    f->pos = 0, f->len = n > 0 ? n : 0;
    if (n <= 0) return -1;
  }
  return f->in[f->pos++];
}
static W decode(File *f) {
  int c = byte(f);
  if (c < 0x80 || f->enc == CHAR8) return f->back_len = 1, c;
  int n = c >= 0xf0 ? 3 : c >= 0xe0 ? 2 : c >= 0xc0 ? 1 : 0;
  f->back_len = 1;
  if (!n) return 0xfffd;
  W r = c & (0x3f >> n);
  while (n--) {
    int d = byte(f);
    if (d < 0 || (d & 0xc0) != 0x80) {
      if (d >= 0) f->pos--;
      return 0xfffd;
    }
    f->back_len++;
    r = r << 6 | (d & 63);
  }
  return r;
}
static W get_unit(File *f, int n, int big) {
  W r = 0;
  for (int i = 0; i < n; i++) {
    int c = byte(f);
    if (c < 0) return i ? 0xfffd : -1;
    r = big ? r << 8 | c : r | (W)c << 8 * i;
  }
  return r;
}
static __attribute__((noinline)) W decode_wide(File *f) {
  int big = f->enc == UTF16BE || f->enc == UTF32BE;
  int n = f->enc < UTF32LE ? 2 : 4;
  W c = get_unit(f, n, big);
  f->back_len = n;
  if (n == 2 && c >> 10 == 0x36) {
    W d = get_unit(f, 2, big);
    f->back_len = 4;
    return d >> 10 == 0x37 ? 0x10000 + ((c & 0x3ff) << 10 | (d & 0x3ff)) : 0xfffd;
  }
  return c;
}
// A mark at the start of the text tells the order of the bytes.
static __attribute__((noinline)) void skip_mark(File *f) {
  unsigned n = f->enc == UTF8 ? 3 : f->enc < UTF32LE ? 2 : 4;
  f->mark_in = 0;
  if (f->pos == f->len) {
    if (byte(f) < 0) return;
    f->pos--;
  }
  while (f->len - f->pos < n) {
    memmove(f->in, f->in + f->pos, f->len - f->pos);
    f->len -= f->pos, f->pos = 0;
    await_fd(f->fd, POLLIN, 0);
    ssize_t r = read(f->fd, f->in + f->len, sizeof f->in - f->len);
    if (r <= 0) return;
    f->len += r;
  }
  unsigned char *p = f->in + f->pos;
  if (f->enc == UTF8) {
    if (!memcmp(p, "\xef\xbb\xbf", 3)) f->pos += 3;
  } else if (n == 2) {
    if (!memcmp(p, "\xfe\xff", 2)) f->pos += 2;
    else if (!memcmp(p, "\xff\xfe", 2)) f->pos += 2, f->enc = UTF16LE;
  } else {
    if (!memcmp(p, "\0\0\xfe\xff", 4)) f->pos += 4;
    else if (!memcmp(p, "\xff\xfe\0\0", 4)) f->pos += 4, f->enc = UTF32LE;
  }
}
static W next(File *f) {
  if (f->back != -2) {
    W c = f->back;
    f->back = -2;
    return c;
  }
  if (f->out && f->can_read) put_out(f);
  if (f->mark_in) skip_mark(f);
  W c = f->enc > CHAR8 ? decode_wide(f) : decode(f);
  if (c == '\r' && f->crlf_in) {
    int n = f->back_len;
    W d = f->enc > CHAR8 ? decode_wide(f) : decode(f);
    if (d == '\n') return f->back_len += n, d;
    if (d >= 0) f->back = d;
  }
  return c;
}
static W readable(File *f) { return f->state ? f->state : f->can_read ? 0 : WRONG; }
W hs_getc(File *f) {
  W s = readable(f);
  return s ? s : next(f);
}
W hs_peekc(File *f) {
  W s = readable(f);
  if (s) return s;
  W c = next(f);
  // After a lone return the next character already waits.
  if (c >= 0 && f->back == -2) f->back = c;
  return c;
}
W hs_flush(File *f) {
  if (f->state == CLOSED) return CLOSED;
  return f->can_write ? put_out(f) : WRONG;
}
static void forget(File *f) {
  for (File **p = &open_files; *p; p = &(*p)->others)
    if (*p == f) {
      *p = f->others;
      break;
    }
}
W hs_close(File *f) {
  if (f->state == CLOSED) return 0;
  if (f->can_write) put_out(f);
  f->state = CLOSED;
  forget(f);
  return close(f->fd);
}
W hs_std_handle(W n) { return (W)&std[n]; }
W hs_set_text(File *f, W enc, W in, W out);
// As in GHC a file is open for one writer or for many readers.
static int locked(struct stat *st, int write) {
  for (File *f = open_files; f; f = f->others)
    if (f->dev == st->st_dev && f->ino == st->st_ino && (write || f->can_write)) return 1;
  return 0;
}
static void file(File *f, int fd, int r, int w) {
  struct stat st;
  if (default_enc) hs_set_text(f, default_enc, 0, 0);
  if ((f < std || f > std + 2) && !fstat(fd, &st) && S_ISREG(st.st_mode)) f->dev = st.st_dev, f->ino = st.st_ino, f->others = open_files, open_files = f;
  f->fd = fd, f->state = 0, f->back = -2;
  f->can_read = r, f->can_write = w;
  f->mode = fd == 2 ? 0 : isatty(fd) ? 1 : 2;
}
W hs_open(P name, W mode) {
  static const int how[] = {O_RDONLY, O_WRONLY | O_CREAT, O_WRONLY | O_CREAT | O_APPEND, O_RDWR | O_CREAT};
  int fd = open((char *)(name + 2), how[mode] | O_CLOEXEC, 0666);
  if (mode || (fd < 0 && errno != ENOENT)) hs_outside = 1;
  else {
    int e = errno;
    look((char *)(name + 2));
    errno = e;
  }
  if (fd < 0) return 0;
  struct stat st;
  if (fstat(fd, &st)) st.st_mode = 0;
  if (!S_ISREG(st.st_mode)) hs_outside = 1;
  if (S_ISDIR(st.st_mode) || (S_ISREG(st.st_mode) && locked(&st, mode != 0))) {
    close(fd);
    errno = S_ISDIR(st.st_mode) ? -2 : -1;
    return 0;
  }
  if (mode == 1 && S_ISREG(st.st_mode) && ftruncate(fd, 0)) {
    int e = errno;
    close(fd);
    errno = e;
    return 0;
  }
  File *f = calloc(1, sizeof *f);
  file(f, fd, mode == 0 || mode == 3, mode != 0);
  return (W)f;
}
W hs_open_fd(W fd, W mode) {
  hs_outside = 1;
  File *f = calloc(1, sizeof *f);
  file(f, fd, mode == 0 || mode == 3, mode != 0);
  return (W)f;
}
// A new file; the X's in its name are replaced.
W hs_open_temp(char *name, W suffix, W mode) {
  int fd = mkstemps(name, suffix);
  if (fd < 0) return 0;
  if (mode) {
    mode_t u = umask(0);
    umask(u);
    fchmod(fd, mode & ~u);
  }
  fcntl(fd, F_SETFD, FD_CLOEXEC);
  return hs_open_fd(fd, 3);
}
// `how`: 0 waits for all n bytes, 1 for some, 2 for none.
W hs_file_read(File *f, unsigned char *to, W n, W how) {
  W s = readable(f), got = 0;
  if (s) return s;
  if (f->back != -2) f->pos -= f->back_len, f->back = -2;
  if (f->out && f->can_read) put_out(f);
  while (got < n) {
    W have = f->len - f->pos;
    if (!have) {
      if (how && got) break;
      if (how == 2) {
        struct pollfd p = {f->fd, POLLIN, 0};
        if (poll(&p, 1, 0) <= 0) break;
      }
      if (byte(f) < 0) break;
      f->pos--;
      continue;
    }
    if (have > n - got) have = n - got;
    memcpy(to + got, f->in + f->pos, have);
    f->pos += have, got += have;
  }
  return got;
}
W hs_file_write(File *f, unsigned char *from, W n) {
  if (f->state) return f->state;
  if (!f->can_write) return WRONG;
  if (f->can_read) unread(f);
  if (f->out + n > sizeof f->buf && put_out(f)) return WRONG;
  standard(f);
  if (n <= sizeof f->buf) {
    memcpy(f->buf + f->out, from, n);
    f->out += n;
    return f->mode < 2 ? put_out(f) : 0;
  }
  while (n > 0) {
    await_fd(f->fd, POLLOUT, 1);
    ssize_t k = write(f->fd, from, threads > 1 && n > 4096 ? 4096 : n);
    if (k < 0 && errno != EINTR && errno != EAGAIN) return WRONG;
    if (k > 0) from += k, n -= k;
  }
  return 0;
}
W hs_duplicate(File *f) {
  if (f->can_write) put_out(f);
  if (f->can_read) unread(f);
  standard(f);
  int fd = fcntl(f->fd, F_DUPFD_CLOEXEC, 3);
  if (fd < 0) return 0;
  File *g = calloc(1, sizeof *g);
  file(g, fd, f->can_read, f->can_write);
  g->mode = f->mode, g->named = f->named, g->enc = f->enc;
  g->mark_in = f->mark_in, g->mark_out = f->mark_out, g->crlf_in = f->crlf_in, g->crlf_out = f->crlf_out;
  return (W)g;
}
W hs_duplicate_to(File *f, File *g) {
  if (f->can_write) put_out(f);
  if (f->can_read) unread(f);
  standard(f), standard(g);
  int fd = g->fd;
  if (g->state == CLOSED) {
    fd = fcntl(f->fd, F_DUPFD_CLOEXEC, 3);
    if (fd < 0) return -1;
  } else {
    if (g->can_write) put_out(g);
    if (dup2(f->fd, fd) < 0) return -1;
    forget(g);
  }
  int mode = f->mode;
  file(g, fd, f->can_read, f->can_write);
  g->mode = mode, g->pos = g->len = g->out = 0;
  return 0;
}
W hs_lock(File *f, W alone, W give_up) {
  int r;
  while ((r = flock(f->fd, (alone == 2 ? LOCK_UN : alone ? LOCK_EX : LOCK_SH) | (give_up ? LOCK_NB : 0))) && errno == EINTR)
    if (interrupted) preempt();
  return !r ? 1 : give_up && errno == EWOULDBLOCK ? 0 : -1;
}
// For code that works on the buffers of a handle itself. See `Shsc.Handle`.
W hs_view_get(File *f, W k) {
  if (f->back != -2) f->pos -= f->back_len, f->back = -2;
  switch (k) {
  case 0: return (W)f->in;
  case 1: return f->pos;
  case 2: return f->len;
  case 3: return (W)f->buf;
  case 4: return f->out;
  default: return sizeof f->in;
  }
}
W hs_view_put(File *f, W pos, W len, W out) {
  f->pos = pos, f->len = len, f->out = out;
  return 0;
}
W hs_fd_read(File *f, void *to, W n) {
  ssize_t r;
  if (f->out && f->can_read) put_out(f);
  standard(f);
  await_fd(f->fd, POLLIN, 0);
  while ((r = read(f->fd, to, n)) < 0 && errno == EINTR)
    if (interrupted) preempt();
  return r < 0 ? WRONG : r;
}
// The next characters, at most n, without waiting for more than one read. The
// bytes stay in the buffer from `f->from` on, for `hs_decoded`.
W hs_decode(File *f, uint32_t *to, W n) {
  if (f->mark_in) skip_mark(f);
  int wide = f->enc > CHAR8, crlf = f->crlf_in;
  W got = 0;
  if (f->pos == f->len) {
    if (byte(f) < 0) return 0;
    f->pos--;
  }
  // A character that the buffer ends in needs the rest of it.
  while (f->enc != CHAR8 && f->len - f->pos < 4) {
    int c = f->in[f->pos], have = f->len - f->pos;
    if (!wide && have >= (c >= 0xf0 ? 4 : c >= 0xe0 ? 3 : c >= 0xc0 ? 2 : 1)) break;
    memmove(f->in, f->in + f->pos, have);
    f->pos = 0, f->len = have;
    await_fd(f->fd, POLLIN, 0);
    ssize_t r = read(f->fd, f->in + have, sizeof f->in - have);
    if (r <= 0) break;
    f->len += r;
  }
  f->from = f->pos, f->crlf_in = 0;
  while (got < n && f->pos < f->len) {
    unsigned have = f->len - f->pos;
    if (got && have < 4 && f->enc != CHAR8 && (wide || f->in[f->pos] >= 0xc0)) break;
    to[got++] = wide ? decode_wide(f) : decode(f);
  }
  f->crlf_in = crlf;
  return got;
}
// Only the first n of those characters were wanted.
W hs_decoded(File *f, W n) {
  int crlf = f->crlf_in;
  f->crlf_in = 0, f->pos = f->from;
  while (n--) f->enc > CHAR8 ? decode_wide(f) : decode(f);
  f->crlf_in = crlf;
  return 0;
}
// Writes characters as they are, newlines too.
W hs_encode(File *f, uint32_t *from, W n) {
  int crlf = f->crlf_out;
  W bad = 0;
  if (f->can_read) unread(f);
  f->crlf_out = 0;
  for (W i = 0; i < n && !bad; i++) {
    if (f->out + 16 > sizeof f->buf) bad = put_out(f);
    f->out += put_char(f, f->buf + f->out, from[i]);
  }
  f->crlf_out = crlf;
  return bad;
}
// Puts n bytes in front of what is still to be read, as many as there is room for.
W hs_unread(File *f, unsigned char *from, W n) {
  W have = f->len - f->pos;
  if (n + have > sizeof f->in) return WRONG;
  memmove(f->in + n, f->in + f->pos, have);
  memcpy(f->in, from, n);
  f->pos = 0, f->len = n + have;
  return 0;
}
W hs_tell(File *f) {
  off_t at = lseek(f->fd, 0, SEEK_CUR);
  if (at < 0) return -1;
  return at - (f->len - f->pos) - (f->back != -2 ? f->back_len : 0) + f->out;
}
W hs_seek(File *f, W mode, W off) {
  if (f->out && put_out(f)) return -1;
  unread(f);
  return lseek(f->fd, off, mode == 0 ? SEEK_SET : mode == 1 ? SEEK_CUR : SEEK_END);
}
// 0 size, 1 whether it can seek, 2 whether it is a terminal, 3 descriptor.
W hs_file(File *f, W what) {
  struct stat st;
  standard(f);
  switch (what) {
  case 0:
    if (f->out) put_out(f);
    return fstat(f->fd, &st) ? -1 : S_ISREG(st.st_mode) ? st.st_size : -2;
  case 1: return lseek(f->fd, 0, SEEK_CUR) >= 0;
  case 2: return isatty(f->fd);
  default: return f->fd;
  }
}
W hs_set_size(File *f, W n) {
  if (f->out) put_out(f);
  return ftruncate(f->fd, n);
}
W hs_set_text(File *f, W enc, W in, W out) {
  if (f->back != -2 && f->pos >= f->back_len) f->pos -= f->back_len, f->back = -2;
  if (f->named != enc) f->mark_in = f->mark_out = enc >> 3, f->named = enc, f->enc = enc & 7;
  f->crlf_in = in, f->crlf_out = out;
  return 0;
}
// The encoding of files that are opened from now on, and of the standard ones.
W hs_default_text(W enc) {
  default_enc = enc;
  for (int i = 0; i < 3; i++) hs_set_text(&std[i], enc, std[i].crlf_in, std[i].crlf_out);
  return 0;
}
// Whether there is input within so many milliseconds; -1 at the end.
W hs_ready(File *f, W ms) {
  W s = readable(f);
  if (s) return s;
  if (f->back != -2 || f->pos < f->len) return 1;
  standard(f);
  U until = now() + (U)ms * 1000000;
  for (;;) {
    struct pollfd p = {f->fd, POLLIN, 0};
    int others = threads > 1;
    if (poll(&p, 1, others ? 0 : ms) > 0) break;
    if (!others || (ms >= 0 && now() >= until)) return 0;
    hs_delay(1000);
  }
  if (byte(f) < 0) return -1;
  f->pos--;
  return 1;
}
extern char **environ;
char *hs_exe_path(void) {
  static char b[4096];
#ifdef __APPLE__
  uint32_t n = sizeof b;
  char raw[4096];
  if (_NSGetExecutablePath(raw, &n) || !realpath(raw, b)) *b = 0;
#else
  ssize_t n = readlink("/proc/self/exe", b, sizeof b - 1);
  b[n > 0 ? n : 0] = 0;
#endif
  return b;
}
W hs_environ(W i) { return (W)environ[i]; }
W hs_is_null(W p) { return p == 0; }
W hs_errno(void) { return errno; }
// `errnoKind` in the library knows the numbers of Linux.
W hs_linux_errno(W n) {
#ifdef __APPLE__
  switch (n) {
  case EADDRINUSE: return 98;
  case EADDRNOTAVAIL: return 99;
  case EAFNOSUPPORT: return 97;
  case EAGAIN: return 11;
  case EALREADY: return 114;
  case EBADMSG: return 74;
  case ECONNABORTED: return 103;
  case ECONNREFUSED: return 111;
  case ECONNRESET: return 104;
  case EDEADLK: return 35;
  case EDESTADDRREQ: return 89;
  case EDQUOT: return 122;
  case EHOSTDOWN: return 112;
  case EHOSTUNREACH: return 113;
  case EIDRM: return 43;
  case EILSEQ: return 84;
  case EINPROGRESS: return 115;
  case EISCONN: return 106;
  case ELOOP: return 40;
  case EMSGSIZE: return 90;
  case EMULTIHOP: return 72;
  case ENAMETOOLONG: return 36;
  case ENETDOWN: return 100;
  case ENETRESET: return 102;
  case ENETUNREACH: return 101;
  case ENOBUFS: return 105;
  case ENODATA: return 61;
  case ENOLCK: return 37;
  case ENOLINK: return 67;
  case ENOMSG: return 42;
  case ENOPROTOOPT: return 92;
  case ENOSR: return 63;
  case ENOSTR: return 60;
  case ENOSYS: return 38;
  case ENOTCONN: return 107;
  case ENOTEMPTY: return 39;
  case ENOTSOCK: return 88;
  case ENOTSUP: return 95;
  case EOPNOTSUPP: return 95;
  case EPFNOSUPPORT: return 96;
  case EPROTO: return 71;
  case EPROTONOSUPPORT: return 93;
  case EPROTOTYPE: return 91;
  case EREMOTE: return 66;
  case ESHUTDOWN: return 108;
  case ESOCKTNOSUPPORT: return 94;
  case ESTALE: return 116;
  case ETIME: return 62;
  case ETIMEDOUT: return 110;
  case ETOOMANYREFS: return 109;
  case EUSERS: return 87;
  }
#endif
  return n;
}
W hs_strerror(W n) { return (W)(n == -1 ? "file is locked" : n == -2 ? "is a directory" : strerror(n)); }
W hs_handle_get(File *f, W k) {
  switch (k) {
  case 0: return readable(f);
  case 1: return f->mode;
  case 2: {
    struct termios t;
    return tcgetattr(f->fd, &t) ? 0 : (t.c_lflag & ECHO) != 0;
  }
  case 4: return f->named;
  case 5: return f->crlf_in | f->crlf_out << 1;
  case 6: return f->can_write;
  default: {
    if (f->state == CLOSED) return -1;
    W c = next(f);
    if (c < 0) hs_close(f);
    return c;
  }
  }
}
W hs_handle_set(File *f, W k, W v) {
  if (k == 0) f->state = v;
  if (k == 1) {
    if (v == 0) put_out(f);
    f->mode = v;
  }
  if (k == 2) {
    struct termios t;
    if (!tcgetattr(f->fd, &t)) {
      t.c_lflag = v ? t.c_lflag | ECHO : t.c_lflag & ~(tcflag_t)ECHO;
      tcsetattr(f->fd, TCSANOW, &t);
    }
  }
  return 0;
}
// Stable names: objects move, so each one that was asked about gets a number.
static W survivor(W w);
#include "ffi.h"
#include "posix.h"
typedef struct { W obj, id; } Name;
static Name *names;  // hash table by address
static size_t name_cap, name_count;
static W name_ids;
static W *name_of(W p) {
  size_t i = ((U)p >> 3) * 0x9e3779b97f4a7c15ul >> 20 & (name_cap - 1);
  while (names[i].obj && names[i].obj != p) i = (i + 1) & (name_cap - 1);
  names[i].obj = p;
  return &names[i].id;
}
static void rehash(size_t cap) {
  Name *old = names;
  size_t n = name_cap;
  if (!(names = calloc(cap, sizeof *names))) die("heap exhausted", 251);
  name_cap = cap;
  for (size_t i = 0; i < n; i++)
    if (old[i].obj) *name_of(old[i].obj) = old[i].id;
  free(old);
}
// Where an object is now, or 0 if nothing has reached it.
static W survivor(W w) {
  P p = (P)w;
  U r = region(p);
  int from = r == 1 || (major && r < 4 && r > 1 && state[old_block(p)] == FROM);
  if (from && (*p & 7) == 7) return *p - 7;
  if (from && !(*p & PIN)) return 0;
  if (major && (r == 4 || r == 5) && !large[large_at[((char *)p - LARGE) / PAGE] - 1].marked) return 0;
  return w;
}
static void stable_moved(void) {
  ffi_moved();
  if (!name_count) return;
  name_count = 0;
  for (size_t i = 0; i < name_cap; i++) {
    if (!names[i].obj) continue;
    // A `StableName` keeps its object, so what nothing has reached has no name.
    names[i].obj = survivor(names[i].obj);
    name_count += names[i].obj != 0;
  }
  rehash(name_cap);
}
W hs_stable_name(P p) {
  while ((unsigned char)*p == IND) p = (P)p[1];
  if (2 * name_count + 2 > name_cap) rehash(name_cap ? 2 * name_cap : 64);
  W *id = name_of((W)p);
  if (!*id) *id = ++name_ids, name_count++;
  return *id;
}
W hs_monotonic(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec * 1000000000l + t.tv_nsec;
}
W hs_gc(void) {
  collect_now(1);
  return 0;
}
W hs_exit(W n) {
  exit(n);
  return 0;
}
W hs_argc(void) { return argc_; }
W hs_argv(W i) { return (W)argv_[i]; }

// ----- characters -----

W hs_gencat(W c) {
  int lo = 0, hi = sizeof cats / sizeof *cats;
  while (hi - lo > 1) {
    int m = (lo + hi) / 2;
    if ((W)(cats[m] >> 5) <= c) lo = m;
    else hi = m;
  }
  return cats[lo] & 31;
}
W hs_iswalpha(W c) { return hs_gencat(c) <= 4; }
W hs_iswalnum(W c) {
  W g = hs_gencat(c);
  return g <= 4 || (g >= 8 && g <= 10);
}
W hs_iswupper(W c) {
  W g = hs_gencat(c);
  return g == 0 || g == 2;
}
W hs_iswlower(W c) { return hs_gencat(c) == 1; }
W hs_iswprint(W c) { return hs_gencat(c) <= 22; }
W hs_iswspace(W c) { return hs_gencat(c) == 22; }
W hs_towupper(W c) { return towupper(c); }
W hs_towlower(W c) { return towlower(c); }

// ----- start -----

static const size_t stack_size = 8ul << 30;

static void segv(int sig, siginfo_t *i, void *u) {
  char *a = i->si_addr;
  if (a >= cur->stack && a < cur->stack + 65536) {
    static const char m[] = "stack overflow\n";
    if (write(2, m, sizeof m - 1)) {}
    _exit(2);
  }
  signal(sig, SIG_DFL);
}
#ifdef SHSC_REPL
static void run(void);
#else
static void run(void) {
  hs_enter_apply1((W)hs_main, 0);
  exit(0);
}
#endif
int main(int argc, char **argv) {
  argc_ = argc, argv_ = argv;
  haskell_thread = 1;
  setlocale(LC_CTYPE, "C.UTF-8");
  file(&std[0], 0, 1, 0), file(&std[1], 1, 0, 1), file(&std[2], 2, 0, 1);
#ifdef SHSC_REPL
  std[1].mode = 0;
#endif
  gc_init();

  // Deep recursion is normal in Haskell, so run on a large stack.
  char *stack = new_stack(stack_size);
  first.stack = stack, first.size = stack_size, first.id = 1;
  static char alt[65536];
  stack_t ss = {.ss_sp = alt, .ss_size = sizeof alt};
  sigaltstack(&ss, 0);
  struct sigaction sa = {.sa_sigaction = segv, .sa_flags = SA_SIGINFO | SA_ONSTACK};
  sigaction(SIGSEGV, &sa, 0);
  sigaction(SIGBUS, &sa, 0);  // the same on macOS

  void **sp = (void **)(stack + stack_size) - SAVED - 2, *old;
  sp[RETURN] = (void *)run;  // which does not return
  hs_switch(&old, sp);
  return 0;
}

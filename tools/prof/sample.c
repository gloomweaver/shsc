// Preloaded sampling profiler for machines without perf: writes the program
// counter of every CPU millisecond to $PROF_OUT, relative to the program.
#define _GNU_SOURCE
#include <dlfcn.h>
#include <link.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/time.h>
#include <ucontext.h>
static unsigned long pcs[1 << 20], base;
static volatile int n;
static void hit(int s, siginfo_t *i, void *u) {
  ucontext_t *c = u;
#ifdef __aarch64__
  unsigned long pc = c->uc_mcontext.pc;
#else
  unsigned long pc = c->uc_mcontext.gregs[REG_RIP];
#endif
  int k = __sync_fetch_and_add(&n, 1);
  if (k < 1 << 20) pcs[k] = pc;
}
static int first(struct dl_phdr_info *i, size_t z, void *d) { return base = i->dlpi_addr, 1; }
__attribute__((constructor)) static void on(void) {
  dl_iterate_phdr(first, 0);
  struct sigaction a = {.sa_sigaction = hit, .sa_flags = SA_SIGINFO | SA_RESTART | SA_ONSTACK};
  sigaction(SIGPROF, &a, 0);
  struct itimerval t = {{0, 1000}, {0, 1000}};
  setitimer(ITIMER_PROF, &t, 0);
}
__attribute__((destructor)) static void off(void) {
  struct itimerval t = {0};
  setitimer(ITIMER_PROF, &t, 0);
  FILE *f = fopen(getenv("PROF_OUT"), "w");
  for (int k = 0; f && k < n && k < 1 << 20; k++) {
    Dl_info i;
    if (pcs[k] - base < 1ul << 32) fprintf(f, "%lx\n", pcs[k] - base);
    else fprintf(f, "%s\n", dladdr((void *)pcs[k], &i) && i.dli_sname ? i.dli_sname : i.dli_fname ? i.dli_fname : "?");
  }
}

// Evaluator behind the interactive prompt: rt.c with this at its end. It gets
// machine code over a socket, puts it where it was linked to go, and runs it.
// The prompt itself lives in another process, so that a crash here does not
// end the session.
#include <dlfcn.h>
#include <poll.h>

static const size_t live_size = 1ul << 30;
static int link_fd;
static int failed;
W hs_repl_failed(void) { return failed = 1; }

static void get(void *to, size_t n) {
  for (char *p = to; n;) {
    ssize_t k = read(link_fd, p, n);
    if (k < 0 && errno == EINTR) continue;
    if (k <= 0) _exit(0);  // the prompt is gone
    p += k, n -= k;
  }
}
static void put(const void *from, size_t n) {
  for (const char *p = from; n;) {
    ssize_t k = write(link_fd, p, n);
    if (k < 0 && errno == EINTR) continue;
    if (k <= 0) _exit(0);
    p += k, n -= k;
  }
}
static void on_interrupt(int sig) {
  if (!serving || !hs_enter_eval) return;
  interrupted = 1;
  tick = 1;
  stop_allocation();
}
// Other threads go on while the user types.
static void wait_for_command(void) {
  struct pollfd p = {link_fd, POLLIN, 0};
  while (threads > 1 && poll(&p, 1, 0) != 1) hs_delay(2000);
}
static void execute(W io) {
  struct sigaction on = {.sa_handler = on_interrupt, .sa_flags = SA_ONSTACK}, off = {.sa_handler = SIG_IGN};
  failed = 0, interrupted = 0;
  sigaction(SIGINT, &on, 0);
  hs_enter_apply1(io, 0);
  sigaction(SIGINT, &off, 0);
  interrupted = 0;
  top = 0, cur->mask = 0, cur->pending = 0;
  hs_flush(&std[1]);
}
static void run(void) {
  char *code = mmap(0, 2 * live_size, PROT_CODE,
                    MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (code == MAP_FAILED) die("cannot reserve memory for code", 1);
  live_data = live_top = code + live_size;
  signal(SIGINT, SIG_IGN);
  link_fd = atoi(argv_[1]);
  fcntl(link_fd, F_SETFD, FD_CLOEXEC);
  argc_ = 1;
  W hello[3] = {(W)code, (W)live_data, live_size};
  put(hello, sizeof hello);
  for (;;) {
    struct { W what, len; } h;
    wait_for_command();
    get(&h, sizeof h);
    switch (h.what) {
    case 'L': {  // address, bytes
      char *to;
      get(&to, 8);
      if (to < live_data && open_code(to, h.len - 8)) die("cannot change memory for code", 1);
      get(to, h.len - 8);
      if (to < live_data) {
        if (close_code(to, h.len - 8)) die("the system does not allow new code", 1);
        __builtin___clear_cache(to, to + h.len - 8);
      }
      else if (to + h.len - 8 > live_top) live_top = to + h.len - 8;
      break;
    }
    case 'H': {  // helpers that the runtime calls
      W a[4];
      get(a, sizeof a);
      hs_enter_eval = (void *)a[0], hs_enter_apply1 = (void *)a[1], hs_enter_apply2 = (void *)a[2];
      hs_reraise = (void *)a[3];
      break;
    }
    case 'R': {  // names, each ended by a zero
      char *b = malloc(h.len);
      get(b, h.len);
      for (char *p = b; p < b + h.len; p += strlen(p) + 1) {
        void *a = dlsym(RTLD_DEFAULT, p);
        put(&a, 8);
      }
      free(b);
      break;
    }
    case 'D': {  // a library to load; answers with an error text
      char *b = malloc(h.len);
      get(b, h.len);
      const char *e = dlopen(b, RTLD_LAZY | RTLD_GLOBAL) ? "" : dlerror();
      W n = strlen(e);
      put(&n, 8);
      put(e, n);
      free(b);
      break;
    }
    case 'X': {  // closure of an action
      W io, r;
      get(&io, 8);
      execute(io);
      r = failed;
      put(&r, 8);
      break;
    }
    case 'A': {  // program name and arguments
      char *b = malloc(h.len + 1);
      get(b, h.len);
      argc_ = 0;
      argv_ = calloc(h.len + 2, sizeof *argv_);
      for (char *p = b; p < b + h.len; p += strlen(p) + 1) argv_[argc_++] = p;
      break;
    }
    case 'C': {  // working directory
      char *b = malloc(h.len);
      get(b, h.len);
      W r = chdir(b) ? errno : 0;
      put(&r, 8);
      free(b);
      break;
    }
    default: _exit(3);
    }
  }
}

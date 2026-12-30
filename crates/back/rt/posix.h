// What `System.Posix.Internals` and packages such as `unix` and `process` ask for.
#include <sys/types.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <utime.h>

W hs_posix_number(W i) {
  static const W numbers[] = {
      O_RDONLY, O_WRONLY, O_RDWR, O_APPEND, O_CREAT, O_EXCL, O_TRUNC, O_NOCTTY, O_NONBLOCK,
      SEEK_CUR, SEEK_SET, SEEK_END, ECHO, TCSANOW, ICANON, VMIN, VTIME, SIGTTOU, SIG_BLOCK, SIG_SETMASK,
      F_GETFL, F_SETFL, F_SETFD, FD_CLOEXEC, sizeof(struct stat), sizeof(struct termios), sizeof(sigset_t),
      S_IFMT, S_IFREG, S_IFDIR, S_IFCHR, S_IFBLK, S_IFIFO, S_IFSOCK};
  return numbers[i];
}
// Functions with a variable number of arguments, and those that are macros.
int hs_open_mode(const char *path, int flags, mode_t mode) { return open(path, flags, mode); }
int hs_fcntl(int fd, int what, long x) { return fcntl(fd, what, x); }
int hs_stat(const char *path, struct stat *s) { return stat(path, s); }
int hs_lstat(const char *path, struct stat *s) { return lstat(path, s); }
int hs_fstat(int fd, struct stat *s) { return fstat(fd, s); }
int hs_mkfifo(const char *path, mode_t mode) { return mkfifo(path, mode); }
int hs_sigemptyset(sigset_t *s) { return sigemptyset(s); }
int hs_sigaddset(sigset_t *s, int sig) { return sigaddset(s, sig); }
W hs_st(struct stat *s, W i) { return i == 0 ? (W)s->st_mode : i == 1 ? (W)s->st_dev : i == 2 ? (W)s->st_ino : i == 3 ? (W)s->st_size : (W)s->st_mtime; }
W hs_lflag(struct termios *t) { return t->c_lflag; }
void hs_set_lflag(struct termios *t, W x) { t->c_lflag = x; }
void *hs_cc(struct termios *t) { return t->c_cc; }
static struct termios *saved_termios[3];
void *hs_saved_termios(int fd) { return fd >= 0 && fd < 3 ? saved_termios[fd] : 0; }
void hs_save_termios(int fd, struct termios *t) {
  if (fd >= 0 && fd < 3) saved_termios[fd] = t;
}

// ----- signals -----

// A handler in C only writes the signal and what is known about it to a pipe. A
// Haskell thread reads it, see `GHC.Conc.Signal`.
static int signals[2] = {-1, -1};
static char installed[128];  // STG_SIG_.. of each, as a positive number, or 0
int64_t nocldstop;
typedef struct { W sig; siginfo_t info; } Signal;
static void on_signal(int sig, siginfo_t *info, void *context) {
  int e = errno;
  Signal s = {sig, *info};
  if (write(signals[1], &s, sizeof s)) {}
  errno = e;
}
W hs_signal_pipe(void) {
  if (signals[0] < 0) {
    if (pipe(signals)) return -1;
    for (int i = 0; i < 2; i++) fcntl(signals[i], F_SETFD, FD_CLOEXEC);
    fcntl(signals[1], F_SETFL, O_NONBLOCK);
  }
  return signals[0];
}
W hs_signal_size(void) { return sizeof(Signal); }
// STG_SIG_DFL, _IGN, _ERR, _HAN and _RST are -1 to -5.
int stg_sig_install(int sig, int what, void *mask) {
  if (sig < 0 || sig >= 128 || (what == -4 && hs_signal_pipe() < 0)) return -3;
  struct sigaction sa = {.sa_flags = SA_ONSTACK | SA_RESTART};
  if (mask) sa.sa_mask = *(sigset_t *)mask;
  if (what == -1) sa.sa_handler = SIG_DFL;
  else if (what == -2) sa.sa_handler = SIG_IGN;
  else if (what == -4 || what == -5) {
    sa.sa_sigaction = on_signal;
    sa.sa_flags |= SA_SIGINFO | (what == -5 ? SA_RESETHAND : 0) | (sig == SIGCHLD && nocldstop ? SA_NOCLDSTOP : 0);
  } else return -3;
  int old = installed[sig];
  if (sigaction(sig, &sa, 0)) return -3;
  installed[sig] = -what;
  return old ? -old : -1;
}
int rtsTimerSignal(void) { return SIGALRM; }
int genericRaise(int sig) { return raise(sig); }

// Around a `fork` in C code. The child has no timer, as `fork` does not pass it on.
static sigset_t before_block;
void blockUserSignals(void) {
  sigset_t s;
  sigfillset(&s);
  sigprocmask(SIG_BLOCK, &s, &before_block);
}
void unblockUserSignals(void) { sigprocmask(SIG_SETMASK, &before_block, 0); }
static void timer(int us) {
  struct itimerval v = {{0, us}, {0, us}};
  if (threads > 1) setitimer(ITIMER_REAL, &v, 0);
}
void stopTimer(void) { timer(0); }
void startTimer(void) { timer(10000); }
int rtsSupportsBoundThreads(void) { return 0; }
// How a program was linked with the runtime system of ghc.
int rts_isProfiled(void) { return 0; }
int rts_isDynamic(void) { return 0; }
int rts_isThreaded(void) { return 0; }
int rts_isDebugged(void) { return 0; }
int rts_isTracing(void) { return 0; }
void errorBelch(const char *s, ...) {
  va_list l;
  va_start(l, s);
  vfprintf(stderr, s, l);
  va_end(l);
  fputc('\n', stderr);
}

// In the child only the thread that called goes on. It runs the action, and the
// program ends there.
pid_t forkProcess(void *action) {
  hs_flush(&std[1]);
  pid_t p = fork();
  if (p) return p;
  struct itimerval off = {0};
  setitimer(ITIMER_REAL, &off, 0);
  // The stacks of the others stay, as nobody knows what they hold.
  all = cur, cur->all_next = cur->all_prev = 0, run_head = run_tail = 0, threads = 1, waiting_for_files = 0;
  signals[0] = signals[1] = -1;
  top = 0, cur->mask = 1;
  hs_enter_apply1(hs_deref_stable_ptr((W)action), 0);
  for (int i = 0; i < 3; i++) hs_flush(&std[i]);
  exit(0);
}
// Packages wait for processes with this. Other threads go on meanwhile, since
// the process may wait for one of them.
pid_t waitpid(pid_t p, int *status, int how) {
  if (!haskell_thread || threads < 2) return wait4(p, status, how, 0);
  for (W us = 100;; us = us < 10000 ? 2 * us : us) {
    pid_t r = wait4(p, status, how | WNOHANG, 0);
    if (r || how & WNOHANG) return r;
    hs_delay(us);
  }
}

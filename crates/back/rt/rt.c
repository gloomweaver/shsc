// Runtime for compiled programs: memory, exceptions, big integers, files.
// Object layout is described in clif.rs.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <gc/gc.h>
#include <gc/gc_inline.h>
#include <locale.h>
#include <math.h>
#include <setjmp.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <ucontext.h>
#include <unistd.h>
#include <wctype.h>

#include "unicode.h"

typedef int64_t W;
typedef uint64_t U;
typedef unsigned __int128 UU;
typedef W *P;

enum { CON, FUN, THUNK = 3, IND, HOLE, ARRAY, BYTES };
#define BLACKHOLE (HOLE | (W)0x0b1ac401 << 32)

extern P hs_main;
extern W hs_enter_eval(W), hs_enter_apply1(W, W), hs_enter_apply2(W, W, W);
extern char hs_reraise[];

static int argc_;
static char **argv_;

static void die(const char *msg, int code) {
  const char *n = argv_ ? strrchr(argv_[0], '/') : 0;
  fflush(stdout);
  fprintf(stderr, "%s: %s\n", n ? n + 1 : argv_ ? argv_[0] : "hs", msg);
  _exit(code);
}

// ----- memory -----

#define SMALL 32
W *hs_free[SMALL + 1], *hs_free_atomic[SMALL + 1];

// The collector must not see our free lists as live objects.
static void gc_start(void) {
  memset(hs_free, 0, sizeof hs_free);
  memset(hs_free_atomic, 0, sizeof hs_free_atomic);
}
W hs_refill(W words, W atomic) {
  P p;
  if (atomic) {
    void *r;
    GC_generic_malloc_many(words * 8, GC_I_PTRFREE, &r);
    p = r;
  } else
    p = GC_malloc_many(words * 8);
  if (!p) die("heap exhausted", 251);
  (atomic ? hs_free_atomic : hs_free)[words] = GC_NEXT(p);
  return (W)p;
}
W hs_alloc(W words, W atomic) {
  P p = atomic ? GC_malloc_atomic(words * 8) : GC_malloc(words * 8);
  if (!p) die("heap exhausted", 251);
  return (W)p;
}
W hs_new_array(W n, W x) {
  P p = (P)hs_alloc(n + 2, 0);
  p[0] = ARRAY;
  p[1] = n;
  for (W i = 0; i < n; i++) p[i + 2] = x;
  return (W)p;
}
W hs_new_bytes(W n) {
  P p = (P)hs_alloc((n + 7) / 8 + 2, 1);
  p[0] = BYTES;
  p[1] = n;
  memset(p + 2, 0, (n + 7) / 8 * 8);
  return (W)p;
}
W hs_bytes_addr(W p) { return p + 16; }

// ----- exceptions -----

typedef struct Frame {
  jmp_buf buf;
  struct Frame *prev;
  W exc;
} Frame;
static Frame *top;

W hs_loop(W p) {
  die("<<loop>>", 1);
  return 0;
}
// A thunk whose evaluation was abandoned raises the same exception again.
static void poison(P p, W exc) {
  p[1] = (W)hs_reraise;
  p[2] = exc;
  p[0] = THUNK;
}
W hs_raise(W exc, W self) {
  extern char __data_start[], _end[];
  Frame *f = top;
  if (!f) die("uncaught exception", 1);
  if (self) poison((P)self, exc);
  jmp_buf regs;
  _setjmp(regs);
  // Every thunk under evaluation is somewhere on the stack up to the handler.
  for (P s = (P)((U)__builtin_frame_address(0) & ~7ul) - sizeof regs / 8 - 8; s < (P)f; s++) {
    U w = *s;
    if (w & 7) continue;
    if (!(w >= (U)__data_start && w < (U)_end) && GC_base((void *)w) != (void *)w) continue;
    if (w && *(P)w == BLACKHOLE) poison((P)w, exc);
  }
  f->exc = exc;
  top = f->prev;
  _longjmp(f->buf, 1);
}
W hs_catch(W io, W handler) {
  Frame f;
  f.prev = top;
  if (_setjmp(f.buf)) return hs_enter_apply2(handler, f.exc, 0);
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
  Big *b = (Big *)hs_alloc(n + 2, 1);
  b->head = BYTES;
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
static U div_word(U *q, const U *a, W n, U d) {
  UU r = 0;
  while (n--) {
    UU x = r << 64 | a[n];
    q[n] = x / d, r = x % d;
  }
  return r;
}
// Knuth's algorithm D. r gets the remainder in m words, q has n - m + 1.
static void divide(U *q, U *r, const U *a, W n, const U *b, W m) {
  int z = __builtin_clzl(b[m - 1]);
  U *u = malloc((n + m + 1) * 8), *v = u + n + 1;
  u[n] = z ? a[n - 1] >> (64 - z) : 0;
  for (W i = n - 1; i >= 0; i--) u[i] = a[i] << z | (z && i ? a[i - 1] >> (64 - z) : 0);
  for (W i = m - 1; i >= 0; i--) v[i] = b[i] << z | (z && i ? b[i - 1] >> (64 - z) : 0);
  for (W j = n - m; j >= 0; j--) {
    UU x = (UU)u[j + m] << 64 | u[j + m - 1], qh, rh;
    if (u[j + m] >= v[m - 1])
      qh = ~0ul, rh = x - qh * v[m - 1];
    else
      qh = x / v[m - 1], rh = x % v[m - 1];
    while (!(rh >> 64) && qh * v[m - 2] > (rh << 64 | u[j + m - 2])) qh--, rh += v[m - 1];
    U c = 0, k = 0;
    for (W i = 0; i < m; i++) {
      UU p = qh * v[i] + k;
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
  free(u);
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
  if (m == 1) {
    U *q = malloc(n * 8);
    r->d[0] = div_word(q, a->d, n, b->d[0]);
    free(q);
  } else
    divide(0, r->d, a->d, n, b->d, m);
  return done(r, a->len < 0);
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
  char *s = GC_malloc_atomic(max + 1), *p = s + max;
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
  return (W)s;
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
  char *s = GC_malloc_atomic(32);
  shortest(x, single, s);
  return (W)s;
}
W hs_double_digits(double x) { return digits(x, 0); }
W hs_float_digits(double x) { return digits(x, 1); }
W hs_double_exp(double x) { char b[40]; return shortest(x, 0, b); }
W hs_float_exp(double x) { char b[40]; return shortest(x, 1, b); }
double hs_read_double(const char *s) { return strtod(s, 0); }

// ----- files -----

enum { CLOSED = -2, WRONG = -3, SEMI = -4 };
typedef struct {
  int fd, state, mode, echo;
  int can_read, can_write;
  W back; // looked-ahead character or -2
  unsigned pos, len, out;
  unsigned char in[8192], buf[8192];
} File;
static File std[3];

static W put_out(File *f) {
  unsigned at = 0;
  while (at < f->out) {
    ssize_t n = write(f->fd, f->buf + at, f->out - at);
    if (n < 0) {
      if (errno == EINTR) continue;
      f->out = 0;
      return WRONG;
    }
    at += n;
  }
  f->out = 0;
  return 0;
}
W hs_putc(File *f, W c) {
  if (f->state) return f->state;
  if (!f->can_write) return WRONG;
  if (f->out + 4 > sizeof f->buf && put_out(f)) return WRONG;
  unsigned char *b = f->buf;
  if (c < 0x80)
    b[f->out++] = c;
  else if (c < 0x800)
    b[f->out++] = 0xc0 | c >> 6, b[f->out++] = 0x80 | (c & 63);
  else if (c < 0x10000)
    b[f->out++] = 0xe0 | c >> 12, b[f->out++] = 0x80 | (c >> 6 & 63), b[f->out++] = 0x80 | (c & 63);
  else
    b[f->out++] = 0xf0 | c >> 18, b[f->out++] = 0x80 | (c >> 12 & 63), b[f->out++] = 0x80 | (c >> 6 & 63),
    b[f->out++] = 0x80 | (c & 63);
  if (f->mode == 0 || (f->mode == 1 && c == '\n')) return put_out(f);
  return 0;
}
static int byte(File *f) {
  if (f->pos == f->len) {
    ssize_t n;
    do n = read(f->fd, f->in, sizeof f->in);
    while (n < 0 && errno == EINTR);
    f->pos = 0, f->len = n > 0 ? n : 0;
    if (n <= 0) return -1;
  }
  return f->in[f->pos++];
}
static W next(File *f) {
  if (f->back != -2) {
    W c = f->back;
    f->back = -2;
    return c;
  }
  int c = byte(f);
  if (c < 0x80) return c;
  int n = c >= 0xf0 ? 3 : c >= 0xe0 ? 2 : c >= 0xc0 ? 1 : 0;
  if (!n) return 0xfffd;
  W r = c & (0x3f >> n);
  while (n--) {
    int d = byte(f);
    if (d < 0 || (d & 0xc0) != 0x80) {
      if (d >= 0) f->pos--;
      return 0xfffd;
    }
    r = r << 6 | (d & 63);
  }
  return r;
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
  if (c >= 0) f->back = c;
  return c;
}
W hs_flush(File *f) {
  if (f->state == CLOSED) return CLOSED;
  return f->can_write ? put_out(f) : WRONG;
}
W hs_close(File *f) {
  if (f->state == CLOSED) return 0;
  if (f->can_write) put_out(f);
  f->state = CLOSED;
  return close(f->fd);
}
W hs_std_handle(W n) { return (W)&std[n]; }
static void file(File *f, int fd, int r, int w) {
  f->fd = fd, f->state = 0, f->echo = 1, f->back = -2;
  f->can_read = r, f->can_write = w;
  f->mode = fd == 2 ? 0 : isatty(fd) ? 1 : 2;
}
W hs_open(P name, W mode) {
  static const int how[] = {O_RDONLY, O_WRONLY | O_CREAT | O_TRUNC, O_WRONLY | O_CREAT | O_APPEND, O_RDWR | O_CREAT};
  int fd = open((char *)(name + 2), how[mode] | O_CLOEXEC, 0666);
  if (fd < 0) return 0;
  File *f = calloc(1, sizeof *f);
  file(f, fd, mode == 0 || mode == 3, mode != 0);
  return (W)f;
}
W hs_is_null(W p) { return p == 0; }
W hs_errno(void) { return errno; }
W hs_strerror(W n) { return (W)strerror(n); }
W hs_handle_get(File *f, W k) {
  switch (k) {
  case 0: return readable(f);
  case 1: return f->mode;
  case 2: return f->echo;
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
  if (k == 2) f->echo = v;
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

static char *stack;
static const size_t stack_size = 8ul << 30;

static void segv(int sig, siginfo_t *i, void *u) {
  char *a = i->si_addr;
  if (a >= stack && a < stack + 65536) {
    static const char m[] = "stack overflow\n";
    if (write(2, m, sizeof m - 1)) {}
    _exit(2);
  }
  signal(sig, SIG_DFL);
}
static void run(void) {
  hs_enter_apply1((W)hs_main, 0);
  exit(0);
}
int main(int argc, char **argv) {
  argc_ = argc, argv_ = argv;
  setlocale(LC_CTYPE, "C.UTF-8");
  file(&std[0], 0, 1, 0), file(&std[1], 1, 0, 1), file(&std[2], 2, 0, 1);
  GC_set_all_interior_pointers(0);
  GC_INIT();
  GC_set_start_callback(gc_start);
  GC_set_warn_proc(GC_ignore_warn_proc);

  // Deep recursion is normal in Haskell, so run on a large stack.
  stack = mmap(0, stack_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (stack == MAP_FAILED) die("cannot reserve a stack", 1);
  mprotect(stack, 65536, PROT_NONE);
  static char alt[65536];
  stack_t ss = {.ss_sp = alt, .ss_size = sizeof alt};
  sigaltstack(&ss, 0);
  struct sigaction sa = {.sa_sigaction = segv, .sa_flags = SA_SIGINFO | SA_ONSTACK};
  sigaction(SIGSEGV, &sa, 0);

  static ucontext_t c, old;
  getcontext(&c);
  c.uc_stack.ss_sp = stack, c.uc_stack.ss_size = stack_size;
  makecontext(&c, run, 0);
  struct GC_stack_base sb = {.mem_base = stack + stack_size};
  struct GC_stack_base was;
  GC_set_stackbottom(GC_get_my_stackbottom(&was), &sb);
  swapcontext(&old, &c);
  return 0;
}

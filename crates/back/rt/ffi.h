// Calls from C into Haskell, references that C holds, and finalizers.

// ----- stable pointers -----

static struct { W obj; size_t next; } *stable;
static size_t stable_cap, stable_top, stable_free;
W hs_new_stable_ptr(W x) {
  size_t i = stable_free;
  if (i) stable_free = stable[i].next;
  else {
    if ((i = ++stable_top) >= stable_cap) {
      stable_cap = stable_cap ? 2 * stable_cap : 64;
      if (!(stable = realloc(stable, stable_cap * sizeof *stable))) die("heap exhausted", 251);
    }
  }
  stable[i].obj = x;
  return i * 8;  // like a pointer, but never one
}
static size_t stable_index(W p) {
  size_t i = (U)p / 8;
  if (p & 7 || !i || i > stable_top || !stable[i].obj) die("deRefStablePtr: invalid stable pointer", 1);
  return i;
}
W hs_deref_stable_ptr(W p) { return stable[stable_index(p)].obj; }
void hs_free_stable_ptr(void *p) {
  size_t i = stable_index((W)p);
  stable[i].obj = 0;
  stable[i].next = stable_free, stable_free = i;
}

// ----- functions for C to call -----

// Each has a small piece of code of its own, which finds its `Slot` one chunk
// further on and jumps to `hs_callback_entry`. That saves the registers with
// the arguments and calls `hs_callback`.
typedef struct Callback {
  W fn;
  struct Callback *next, *prev;
  // i, f or d for each argument, then for the result, or v. On macOS also w, h
  // and b for integers of 4, 2 and 1 bytes.
  char kinds[];
} Callback;
typedef struct Slot {
  Callback *cb;
  void *entry;
} Slot;
#define CHUNK 65536ul
static Callback *callbacks;
static Slot *free_slots;
static __thread int haskell_thread;  // is this the one that Haskell runs on?
static int finalizing;
void hs_callback_entry(void);
#if defined __aarch64__
enum { INTS = 8 };
__asm__(".text\n.p2align 2\n.globl " SYM(hs_callback_entry) "\n" SYM(hs_callback_entry) ":\n"
        "stp x29, x30, [sp, #-144]!\nmov x29, sp\n"
        "stp x0, x1, [sp, #16]\nstp x2, x3, [sp, #32]\nstp x4, x5, [sp, #48]\nstp x6, x7, [sp, #64]\n"
        "stp d0, d1, [sp, #80]\nstp d2, d3, [sp, #96]\nstp d4, d5, [sp, #112]\nstp d6, d7, [sp, #128]\n"
        "ldr x0, [x17]\nadd x1, sp, #16\nadd x2, sp, #144\nbl " SYM(hs_callback) "\n"
        "ldr x0, [sp, #16]\nldr d0, [sp, #80]\nldp x29, x30, [sp], #144\nret\n");
// adr x17, slot; ldr x16, [x17, #8]; br x16; nop
static const uint32_t jump_code[4] = {0x10000011 | (CHUNK >> 2) << 5, 0xf9400630, 0xd61f0200, 0xd503201f};
#else
enum { INTS = 6 };
__asm__(".text\n.p2align 2\n.globl " SYM(hs_callback_entry) "\n" SYM(hs_callback_entry) ":\n"
        "pushq %rbp\nmovq %rsp, %rbp\nsubq $112, %rsp\n"
        "movq %rdi, (%rsp)\nmovq %rsi, 8(%rsp)\nmovq %rdx, 16(%rsp)\nmovq %rcx, 24(%rsp)\nmovq %r8, 32(%rsp)\nmovq %r9, 40(%rsp)\n"
        "movsd %xmm0, 48(%rsp)\nmovsd %xmm1, 56(%rsp)\nmovsd %xmm2, 64(%rsp)\nmovsd %xmm3, 72(%rsp)\n"
        "movsd %xmm4, 80(%rsp)\nmovsd %xmm5, 88(%rsp)\nmovsd %xmm6, 96(%rsp)\nmovsd %xmm7, 104(%rsp)\n"
        "movq (%r11), %rdi\nmovq %rsp, %rsi\nleaq 16(%rbp), %rdx\ncall " SYM(hs_callback) "\n"
        "movq (%rsp), %rax\nmovsd 48(%rsp), %xmm0\nleave\nret\n");
// lea r11, [rip + slot]; jmp [r11 + 8]
static const unsigned char jump_code[16] = {0x4c, 0x8d, 0x1d, (CHUNK - 7) & 0xff, (CHUNK - 7) >> 8, 0, 0,
                                            0x41, 0xff, 0x63, 0x08, 0xcc, 0xcc, 0xcc, 0xcc, 0xcc};
#endif
_Static_assert(sizeof(Slot) == 16 && sizeof jump_code == 16, "code and slots are equally far apart");

W hs_new_callback(W fn, const char *kinds) {
  if (!free_slots) {
    char *code = mmap(0, 2 * CHUNK, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (code == MAP_FAILED) die("cannot make a function pointer", 1);
    for (size_t i = 0; i < CHUNK; i += 16) memcpy(code + i, jump_code, 16);
    if (mprotect(code, CHUNK, PROT_READ | PROT_EXEC)) die("the system does not allow new function pointers", 1);
    __builtin___clear_cache(code, code + CHUNK);
    Slot *s = (Slot *)(code + CHUNK);
    for (size_t i = 0; i < CHUNK / 16; i++) s[i].cb = (Callback *)free_slots, free_slots = &s[i];
  }
  Slot *s = free_slots;
  free_slots = (Slot *)s->cb;
  Callback *c = malloc(sizeof *c + strlen(kinds) + 1);
  if (!c) die("heap exhausted", 251);
  strcpy(c->kinds, kinds);
  c->fn = fn, c->prev = 0, c->next = callbacks;
  if (callbacks) callbacks->prev = c;
  callbacks = c;
  s->cb = c, s->entry = (void *)hs_callback_entry;
  return (W)s - CHUNK;
}
void hs_free_fun_ptr(void (*f)(void)) {
  Slot *s = (Slot *)((char *)f + CHUNK);
  Callback *c = s->cb;
  if (c->prev) c->prev->next = c->next;
  else callbacks = c->next;
  if (c->next) c->next->prev = c->prev;
  free(c);
  s->entry = 0;
  s->cb = (Callback *)free_slots, free_slots = s;
}
static void from_c(void) {
  // Haskell threads all run on one thread of the system.
  if (!haskell_thread) die("a C library called a Haskell function from a thread of its own, which is not supported", 1);
  if (finalizing) die("error: a C finalizer called back into Haskell; use Foreign.Concurrent.newForeignPtr for that", 1);
}
// The next argument on the stack.
static U from_stack(char **at, char kind) {
  size_t n = 8;
#ifdef __APPLE__
  n = kind == 'f' || kind == 'w' ? 4 : kind == 'h' ? 2 : kind == 'b' ? 1 : 8;
#endif
  char *p = (char *)(((U)*at + n - 1) & ~(n - 1));
  U x = 0;
  memcpy(&x, p, n);
  *at = p + n;
  return x;
}
__attribute__((used)) void hs_callback(Callback *c, U *regs, char *stack) {
  from_c();
  size_t n = strlen(c->kinds) - 1, ints = 0, floats = 0;
  char result = c->kinds[n];
  U a[n + 1];
  for (size_t i = 0; i < n; i++) {
    char k = c->kinds[i];
    if (k != 'f' && k != 'd') a[i] = ints < INTS ? regs[ints++] : from_stack(&stack, k);
    else a[i] = floats < 8 ? regs[INTS + floats++] : from_stack(&stack, k);
    if (k == 'f') {
      float f;
      memcpy(&f, &a[i], 4);
      double d = f;
      memcpy(&a[i], &d, 8);
    }
  }
  hs_enter_apply2(c->fn, (W)a, 0);
  if (result == 'i') regs[0] = a[n];
  if (result == 'd') regs[INTS] = a[n];
  if (result == 'f') {
    double d;
    memcpy(&d, &a[n], 8);
    float f = d;
    memcpy(&regs[INTS], &f, 4);
  }
}

// From the functions that `foreign export' makes.
W hs_exported(W fn, W args) {
  from_c();
  return hs_enter_apply2(fn, args, 0);
}

// ----- finalizers -----

// The object that a finalizer waits for is a byte array that holds the number
// of its entry here. The last finalizer that was added runs first.
typedef struct Fin {
  struct Fin *next;
  void (*fn)();  // or a Haskell action
  void *env, *ptr;
  W action;
  int has_env;
} Fin;
static struct { W key; Fin *first; size_t next; } *finals;
static size_t final_cap, final_top, final_free;
static size_t c_bytes, c_limit = 64ul << 20;  // memory that finalizers will free

static int any_finals(void) { return final_top > 0; }
static void run_finals_at_exit(void);
W hs_add_finalizer(P key, void *fn, void *env, void *ptr, W has_env, W action) {
  size_t i = key[2];
  if (!i) {
    static int once;
    if (!once++) atexit(run_finals_at_exit);
    if ((i = final_free)) final_free = finals[i].next;
    else if ((i = ++final_top) >= final_cap) {
      final_cap = final_cap ? 2 * final_cap : 64;
      if (!(finals = realloc(finals, final_cap * sizeof *finals))) die("heap exhausted", 251);
    }
    finals[i].key = (W)key, finals[i].first = 0;
    key[2] = i;
  }
  Fin *f = malloc(sizeof *f);
  if (!f) die("heap exhausted", 251);
  *f = (Fin){finals[i].first, fn, env, ptr, action, has_env};
  finals[i].first = f;
  return 0;
}
static void run_c(Fin *f) {
  finalizing++;
  if (f->has_env) f->fn(f->env, f->ptr);
  else f->fn(f->ptr);
  finalizing--;
}
// Runs them now, for `finalizeForeignPtr`.
W hs_finalize(P key) {
  size_t i = key[2];
  while (i && finals[i].first) {
    Fin *f = finals[i].first, g = *f;
    finals[i].first = f->next;
    free(f);
    if (g.fn) run_c(&g);
    else hs_enter_apply1(g.action, 0);
  }
  return 0;
}
static void run_finals_at_exit(void) {
  if (!haskell_thread) return;
  for (size_t i = 1; i <= final_top; i++)
    while (finals[i].key && finals[i].first) {
      Fin *f = finals[i].first;
      finals[i].first = f->next;
      if (f->fn) run_c(f);
    }
}
static void free_c(void *p) { free(p); }
W hs_malloc_for(P key, W n) {
  c_bytes += n + 16;
  if (c_bytes > c_limit) {
    c_bytes = 0;
    collect_now(1);
    // What is still in use was not counted again, so wait longer.
    if (c_limit < 1ul << 32) c_limit += c_limit / 2;
  }
  void *p = aligned_alloc(16, ((size_t)n + 31) & ~15ul);
  if (!p) return 0;
  hs_add_finalizer(key, (void (*)())free_c, 0, p, 0, 0);
  return (W)p;
}

// ----- for the collector -----

static void ffi_roots(void) {
  for (size_t i = 1; i <= stable_top; i++) visit(&stable[i].obj);
  for (Callback *c = callbacks; c; c = c->next) visit(&c->fn);
  for (size_t i = 1; i <= final_top; i++)
    if (finals[i].key)
      for (Fin *f = finals[i].first; f; f = f->next) visit(&f->action);
}
static Fin *dead_finals;
// When it is known what survives.
static void ffi_moved(void) {
  for (size_t i = 1; i <= final_top; i++) {
    if (!finals[i].key || (finals[i].key = survivor(finals[i].key))) continue;
    Fin **end = &finals[i].first;
    while (*end) end = &(*end)->next;
    *end = dead_finals, dead_finals = finals[i].first;
    finals[i].next = final_free, final_free = i;
  }
}
// After the collection. Haskell's get a thread each.
static void run_dead_finals(void) {
  while (dead_finals) {
    Fin *f = dead_finals;
    dead_finals = f->next;
    if (f->fn) run_c(f);
    else hs_fork(f->action);
    free(f);
  }
}
W hs_touch(W x) { return x; }
W hs_set_errno(W n) {
  errno = n;
  return 0;
}

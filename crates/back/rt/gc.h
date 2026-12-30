// Garbage collector: two generations, mostly copying.
//
// New objects are allocated one after the other in the nursery. When it is
// full, what is still in use is copied to other blocks of the nursery ("aged"),
// and to the old generation the next time. This matters for lazy lists: a tail
// in the old generation keeps all alive that comes after it, though nobody else
// may want it. Now and then the old generation is copied as well. Stacks are not described by the
// compiler: any word on them may be a pointer, so objects that they seem to
// refer to stay where they are ("pinned"). Fields of objects are described by
// the headers, and are updated when what they refer to moves.
//
// Header, from the low end: kind (8 bits), pointer fields (12), other fields
// (11), pinned (1, during a collection), constructor tag or arity (32).
// Pointers come before other fields. Arrays and bytes have their size in words
// in place of the two counts, except for large objects. Partial applications
// have PAP for a count and describe their arguments themselves.
//
// Each kind of memory has address ranges of its own, 64 GB each, so that the
// upper bits of a pointer tell what it leads to:
//   1 nursery, 2-3 old generation, 4-5 large objects (never move), 6 threads.
// Everything else (static objects, C memory) is not touched. Static constants
// become roots once they are evaluated.

enum { CON, FUN, THUNK = 3, IND, HOLE, ARRAY, BYTES = 8, FREE };
#define MAGIC ((W)0x0b1ac401 << 32)
#define PAP 0xfff
#define PIN ((W)1 << 31)
#define SHAPE 0x7fffff00  // the counts
#define header(kind, ptrs, raws) ((W)(kind) | (W)(ptrs) << 8 | (W)(raws) << 20)
#define is_hole(p) ((*(P)(p) & (W)0xffffffff000000ff) == (HOLE | MAGIC))

#define REGION 36
#define region(p) (((U)(p) >> REGION) - FIRST_REGION)
#define REGION_AT(n) ((char *)((FIRST_REGION + (n)) << REGION))
#define young(p) (region(p) == 1)
#define YOUNG REGION_AT(1)
#define OLD REGION_AT(2)
#define LARGE REGION_AT(4)
#define THREADS REGION_AT(6)
#define BLOCK 32768ul
#define PAGE 4096ul
#define BIGGEST 1024  // words of an object that is not large
// The nursery fits a processor's cache at first. It grows as long as much of
// what is in it survives, which costs more than the cache gains.
static size_t nursery_size = 4ul << 20;
#define NURSERY_MOST (16ul << 20)
#define KEEP (16ul << 20)  // the old generation may always grow this far

// Generated code allocates between these; the timer sets the limit to zero.
struct { char *at; char *volatile limit; } hs_heap;
static char *real_limit;

typedef struct {
  W *v;
  size_t n, cap;
} Vec;
static void die(const char *msg, int code);
static void push(Vec *s, W x) {
  if (s->n == s->cap) {
    s->cap = s->cap ? 2 * s->cap : 1024;
    if (!(s->v = realloc(s->v, s->cap * 8))) die("heap exhausted", 251);
  }
  s->v[s->n++] = x;
}

// ----- memory from the system -----

typedef struct {
  char *start;
  size_t mapped, most;
} Range;
static Range nursery = {YOUNG, 0, 1ul << REGION}, olds = {OLD, 0, 2ul << REGION},
             larges = {LARGE, 0, 2ul << REGION}, threadmem = {THREADS, 0, 1ul << REGION};
static void reserve(Range *r) {
  if (mmap(r->start, r->most, PROT_NONE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE | MAP_FIXED_NOREPLACE, -1, 0) != r->start)
    die("cannot reserve memory for the heap", 1);
}
static void grow(Range *r, size_t to) {
  if (to <= r->mapped) return;
  size_t step = 1ul << 20;
  to = (to + step - 1) & ~(step - 1);
  if (to > r->most || mprotect(r->start + r->mapped, to - r->mapped, PROT_READ | PROT_WRITE)) die("heap exhausted", 251);
  r->mapped = to;
}

// ----- blocks of the nursery and the old generation -----

#define OLD_BLOCKS ((2ul << REGION) / BLOCK)
enum { UNUSED, USED, FROM, GIVEN_BACK };
static unsigned char *state;  // of old blocks
static size_t old_blocks, old_used;  // ever used; in use now
static Vec free_blocks;
static char *old_at, *old_end;
static size_t old_limit = KEEP;
#define old_block(p) (((char *)(p) - OLD) / BLOCK)

static size_t young_blocks;    // in the nursery
static Vec gaps;               // between pinned objects: start, end
static size_t next_block, next_gap;
static size_t budget;          // to allocate before the next collection
// By nursery block. The later two are for the collection that is going on, and
// become the first two after it.
enum { PINS = 1, AGED = 2, NEW_PINS = 4, NEW_AGED = 8 };
static unsigned char *marks;
static char *aged_at, *aged_end;
static size_t copied;  // bytes

static void clear(char *from, char *to) {
  if (from < to) *(P)from = FREE | (to - from) / 8 << 32;
}
static W odd_words(P p, W h);
static inline W words(P p, W h) {
  W n = (h >> 8 & 0xfff) + (h >> 20 & 0x7ff);
  if ((h & 0xff) == CON) return 1 + n;
  if (n && (h & 0xff) <= HOLE && (h >> 8 & 0xfff) != PAP) return 2 + n;
  return odd_words(p, h);
}
__attribute__((noinline)) static W odd_words(P p, W h) {
  W n = (h >> 8 & 0xfff) + (h >> 20 & 0x7ff);
  switch (h & 0xff) {
  case FUN: return (h >> 8 & 0xfff) == PAP ? 4 + (p[2] & 0xffff) : 2 + n;
  case THUNK:
  case IND:
  case HOLE: return 2 + (n ? n : 1);
  case ARRAY:
  case BYTES: return h >> 8 & 0x7fffff;
  case FREE: return h >> 32;
  }
  fprintf(stderr, "heap object %p has header %lx\n", (void *)p, (long)h);
  abort();
}

// Where objects start in a block, one bit per word. Made for the blocks that
// stacks point into, as far as they do, and found by `map_of`.
typedef struct {
  P done;  // objects from here on are not in the map yet
  U bits[BLOCK / 8 / 64];
} Map;
static unsigned *map_of;  // of nursery and old blocks, 0 for none
static Map *maps;
static size_t map_count, map_cap;
static Vec mapped;  // numbers of the blocks
#define block_number(p) (((char *)(p) - YOUNG) / BLOCK)
#define block_start(i) (YOUNG + (i) * BLOCK)

static Map *map(size_t b, P upto) {
  P start = (P)block_start(b), end = start + BLOCK / 8;
  if (!map_of[b]) {
    if (map_count + 1 >= map_cap) {
      map_cap = map_cap ? 2 * map_cap : 64;
      if (!(maps = realloc(maps, map_cap * sizeof *maps))) die("heap exhausted", 251);
    }
    map_of[b] = ++map_count;
    push(&mapped, b);
    memset(&maps[map_count], 0, sizeof *maps);
    maps[map_count].done = start;
  }
  Map *m = &maps[map_of[b]];
  P p = m->done;
  for (; p <= upto && p < end; p += words(p, *p)) m->bits[(p - start) / 64] |= 1ul << ((p - start) & 63);
  m->done = p;
  return m;
}

// ----- large objects -----

typedef struct {
  char *start;
  size_t pages;
  int marked;
} Big_;
static Big_ *large;
static size_t large_n, large_cap, large_bytes, large_scanned;
static unsigned *large_at;  // by page: number of the object, plus one
static Vec large_free;      // first page, number of pages
static size_t large_top;

static P large_alloc(W n) {
  size_t pages = (n * 8 + PAGE - 1) / PAGE, at = 0;
  size_t i;
  for (i = 0; i < large_free.n && large_free.v[i + 1] < (W)pages; i += 2) {}
  if (i < large_free.n) {
    at = large_free.v[i];
    large_free.v[i] += pages, large_free.v[i + 1] -= pages;
  } else {
    at = large_top;
    grow(&larges, (large_top + pages) * PAGE);
    large_top += pages;
  }
  if (large_n == large_cap) {
    large_cap = large_cap ? 2 * large_cap : 64;
    if (!(large = realloc(large, large_cap * sizeof *large))) die("heap exhausted", 251);
  }
  large[large_n++] = (Big_){LARGE + at * PAGE, pages, 0};
  for (size_t k = 0; k < pages; k++) large_at[at + k] = large_n;
  large_bytes += pages * PAGE;
  return (P)(LARGE + at * PAGE);
}
static int by_start(const void *a, const void *b) {
  W x = *(const W *)a, y = *(const W *)b;
  return x < y ? -1 : x > y;
}
static char *pinned_at, *pinned_end;
static void large_sweep(void) {
  if (pinned_end && !large[large_at[(pinned_end - 1 - LARGE) / PAGE] - 1].marked) pinned_at = pinned_end = 0;
  size_t n = 0;
  for (size_t i = 0; i < large_n; i++) {
    size_t at = (large[i].start - LARGE) / PAGE, pages = large[i].pages;
    if (large[i].marked) {
      large[i].marked = 0;
      large[n++] = large[i];
      for (size_t k = 0; k < pages; k++) large_at[at + k] = n;
    } else {
      for (size_t k = 0; k < pages; k++) large_at[at + k] = 0;
      if (pages >= 64) give_back(large[i].start, pages * PAGE);
      large_bytes -= pages * PAGE;
      push(&large_free, at), push(&large_free, pages);
    }
  }
  large_n = n;
  // Neighbours become one.
  qsort(large_free.v, large_free.n / 2, 16, by_start);
  size_t m = 0;
  for (size_t i = 0; i < large_free.n; i += 2) {
    W at = large_free.v[i], k = large_free.v[i + 1];
    if (!k) continue;
    if (m && large_free.v[m - 2] + large_free.v[m - 1] == at) large_free.v[m - 1] += k;
    else large_free.v[m] = at, large_free.v[m + 1] = k, m += 2;
  }
  large_free.n = m;
}

// ----- roots that are not on stacks -----

// Old places that may refer to the nursery, and evaluated static constants.
static Vec remembered, constants;
static void remember(W *slot) {
  if (remembered.n && remembered.v[remembered.n - 1] == (W)slot) return;
  if (remembered.n == remembered.cap && remembered.n > 1 << 16) {
    // The same places again and again?
    qsort(remembered.v, remembered.n, 8, by_start);
    size_t n = 0;
    for (size_t i = 0; i < remembered.n; i++)
      if (!n || remembered.v[n - 1] != remembered.v[i]) remembered.v[n++] = remembered.v[i];
    remembered.n = n < remembered.cap / 2 ? n : remembered.n;
  }
  push(&remembered, (W)slot);
}
// After writing a pointer to an object that is not in the nursery.
W hs_write(W *slot) {
  if (young(*slot)) remember(slot);
  return 0;
}
// After evaluating a thunk that is not in the nursery.
W hs_update(P p) {
  if (region(p) - 1 > 5) push(&constants, (W)&p[1]);
  return hs_write(&p[1]);
}

// ----- collecting -----

static int major;
static Vec work, pinned;  // objects to scan; numbers of blocks with pins
static size_t pinned_bytes;
static void mark_thread(W t);

static P old_alloc(W n) {
  if (old_at + n * 8 > old_end) {
    clear(old_at, old_end);
    size_t b;
    if (free_blocks.n) b = free_blocks.v[--free_blocks.n];
    else {
      b = old_blocks++;
      grow(&olds, old_blocks * BLOCK);
    }
    state[b] = USED;
    old_used++;
    old_at = OLD + b * BLOCK, old_end = old_at + BLOCK;
  }
  P p = (P)old_at;
  old_at += n * 8;
  return p;
}
// The same in an unused block of the nursery.
static P aged_alloc(W n) {
  if (aged_at + n * 8 > aged_end) {
    clear(aged_at, aged_end);
    while (next_block < young_blocks && marks[next_block]) next_block++;
    if (next_block == young_blocks) grow(&nursery, ++young_blocks * BLOCK);
    marks[next_block] = NEW_AGED;
    aged_at = block_start(next_block++), aged_end = aged_at + BLOCK;
  }
  P p = (P)aged_at;
  aged_at += n * 8;
  return p;
}
static void mark_large(P p) {
  unsigned i = large_at[((char *)p - LARGE) / PAGE];
  if (!i || large[i - 1].marked) return;
  large[i - 1].marked = 1;
  push(&work, (W)large[i - 1].start);
}
static inline void visit(W *slot) {
  P p = (P)*slot;
  for (;;) {
    U r = region(p);
    if (r - 1 > 5) return;
    if (!(r == 1 || (major && r < 4 && state[old_block(p)] == FROM))) {
      if (major && r >= 4) {
        if (r < 6) mark_large(p);
        else mark_thread((W)p);
      }
      return;
    }
    W h = *p;
    if ((h & 7) == 7) {
      *slot = h - 7;
      return;
    }
    if ((h & 0xff) != IND) break;
    *slot = p[1];
    p = (P)p[1];
  }
  W h = *p;
  if (h & PIN) return;
  int m = young(p) ? marks[block_number(p)] : AGED;
  if (m & NEW_AGED) return;
  W n = words(p, h);
  P to = m & AGED ? old_alloc(n) : aged_alloc(n);
  copied += n * 8;
  for (W i = 0; i < n; i++) to[i] = p[i];
  *p = (W)to | 7;
  *slot = (W)to;
  push(&work, (W)to);
}
static void scan(P p) {
  W h = *p;
  P s = p + 1, e = s;
  switch (h & 0xff) {
  case CON: e = s + (h >> 8 & 0xfff); break;
  case FUN:
    if ((h >> 8 & 0xfff) == PAP) {
      int home = !young(p);
      for (W i = 0, n = p[2] & 0xffff, raw = p[2] >> 16; i <= n; i++)
        if (!i || !(raw >> (i - 1) & 1)) {
          visit(&p[i + 3]);
          if (home && young(p[i + 3])) remember(&p[i + 3]);
        }
      return;
    }
    // Otherwise like a thunk.
    s = p + 2, e = s + (h >> 8 & 0xfff);
    break;
  case THUNK: s = p + 2, e = s + (h >> 8 & 0xfff); break;
  case IND: e = s + 1; break;
  case ARRAY: s = p + 2, e = s + p[1]; break;
  default: return;
  }
  if (young(p))
    for (; s < e; s++) visit(s);
  else
    for (; s < e; s++) {
      visit(s);
      if (young(*s)) remember(s);
    }
}

// A word from a stack: keeps in place what it points to or into.
static void pin(W w) {
  U r = region(w);
  if (r - 1 > 5) return;
  if (r >= 4) {
    if (!major) return;
    if (r == 6) mark_thread(w);
    else if ((size_t)((char *)w - LARGE) < large_top * PAGE) mark_large((P)w);
    return;
  }
  if (r == 1) {
    if ((char *)w >= YOUNG + young_blocks * BLOCK) return;
  } else if (!major || (char *)w >= OLD + old_blocks * BLOCK || state[old_block(w)] != FROM)
    return;
  size_t b = block_number(w);
  Map *m = map(b, (P)w);
  W i = ((char *)w - block_start(b)) / 8, k = i / 64;
  U bits = m->bits[k] & (~0ul >> (63 - (i & 63)));
  while (!bits) bits = m->bits[--k];
  P p = (P)block_start(b) + k * 64 + (63 - __builtin_clzl(bits));
  W h = *p;
  if (h & PIN || (h & 0xff) == FREE) return;
  *p = h | PIN;
  pinned_bytes += words(p, h) * 8;
  if (r > 1) push(&pinned, b);
  else if (!(marks[b] & NEW_PINS)) marks[b] |= NEW_PINS, push(&pinned, b);
  push(&work, (W)p);
}
static void pin_range(void *from, void *to) {
  for (W *s = (W *)((U)from & ~7ul); s < (W *)to; s++) pin(*s);
}

static void roots(void);
// Frames of code made by clang have words that are not in use, with leftovers
// that may point to anything. `frames.rs` says which: a bit for each word below
// the frame pointer, for the return address in that frame.
// If the highest bit is set, the bits take the place of the next entry.
typedef const struct { int at; unsigned dead; } Frame_info;
extern Frame_info hs_frames[] FRAMES_START, hs_frames_end[] FRAMES_END;
static Frame_info **frame_table;
static U frame_mask;
static U returns_to(Frame_info *f) { return (U)&f->at + f->at; }
static U dead_words(U address) {
  if (!frame_table) {
    size_t n = hs_frames_end - hs_frames, size = 64;
    while (size < 2 * n) size *= 2;
    frame_table = calloc(size, sizeof *frame_table);
    if (!frame_table) die("out of memory", 1);
    frame_mask = size - 1;
    for (Frame_info *f = hs_frames; f < hs_frames_end; f++) {
      U i = returns_to(f) >> 2 & frame_mask;
      while (frame_table[i]) i = (i + 1) & frame_mask;
      frame_table[i] = f;
      if (f->dead >> 31) f++;
    }
  }
  for (U i = address >> 2 & frame_mask; frame_table[i]; i = (i + 1) & frame_mask)
    if (returns_to(frame_table[i]) == address) {
      Frame_info *f = frame_table[i];
      return f->dead >> 31 ? *(const U *)(f + 1) : f->dead;
    }
  return 0;
}
// `f` is the innermost frame: the address of the next one, and a return address.
static void pin_stack(void *from, void *frame, void *to) {
#ifdef __aarch64__
  if (hs_frames)
    for (W *f = frame, *next; (void *)f >= from && (void *)(f + 2) <= to && !((U)f & 7); f = next) {
      next = (W *)*f;
      if (next < f + 2 || (void *)next >= to) break;
      U dead = dead_words(f[1]);
      if (!dead) continue;
      W *s = next - 64 > f + 2 ? next - 64 : f + 2;
      pin_range(from, s);
      for (; s < next; s++)
        if (!(dead >> (next - s - 1) & 1)) pin(*s);
      from = next;
    }
#endif
  pin_range(from, to);
}
// Where the stack begins for the next collection, or 0 if all of it counts.
static void *scan_from;
static size_t stack_bytes(void);
static void sweep_threads(void);
static void stable_moved(void);
static int gc_stats, gc_stress;
static size_t gc_minor, gc_major;
static U gc_time, allocated;
static U now(void);

// Pinned objects of a block survive; the rest is free.
static void sweep_block(size_t b) {
  P start = (P)block_start(b), end = start + BLOCK / 8, hole = start;
  int is_young = young(start);
  Map *m = map(b, 0);  // what is not in it is not pinned
  for (W k = 0; k < (W)(BLOCK / 8 / 64); k++)
    for (U bits = m->bits[k]; bits; bits &= bits - 1) {
      P p = start + k * 64 + __builtin_ctzl(bits);
      W h = *p;
      if ((h & 7) == 7 || !(h & PIN)) continue;
      *p = h & ~PIN;
      clear((char *)hole, (char *)p);
      if (is_young && p - hole >= 64) push(&gaps, (W)hole), push(&gaps, (W)p);
      hole = p + words(p, *p);
    }
  clear((char *)hole, (char *)end);
  if (is_young && end - hole >= 64) push(&gaps, (W)hole), push(&gaps, (W)end);
}

__attribute__((noinline)) static void collect(int all_of_it) {
  U t0 = gc_stats ? now() : 0;
  major = all_of_it || gc_stress == 1 || old_used * BLOCK + large_bytes > old_limit;
  clear(hs_heap.at, real_limit);
  if (major) {
    clear(old_at, old_end);
    old_at = old_end = 0;
    for (size_t i = 0; i < old_blocks; i++)
      if (state[i] == USED) state[i] = FROM;
    old_used = 0;
    remembered.n = 0;
  }
  pinned_bytes = copied = 0;
  // Everything that stays where it is has to be known before anything moves.
  roots();
  if (major) {
    for (size_t i = 0; i < constants.n; i++) {
      W *s = (W *)constants.v[i];
      visit(s);
      if (young(*s)) remember(s);
    }
  } else {
    Vec old = remembered;
    remembered = (Vec){0};
    for (size_t i = 0; i < old.n; i++) {
      W *s = (W *)old.v[i];
      visit(s);
      if (young(*s)) remember(s);
    }
    free(old.v);
    for (size_t i = large_scanned; i < large_n; i++) scan((P)large[i].start);
  }
  while (work.n) scan((P)work.v[--work.n]);
  stable_moved();

  gaps.n = 0, next_gap = 0;
  for (size_t i = 0; i < pinned.n; i++) {
    size_t b = pinned.v[i];
    if (block_start(b) >= OLD) {
      size_t o = old_block(block_start(b));
      if (state[o] != FROM) continue;
      state[o] = USED;
      old_used++;
    }
    sweep_block(b);
  }
  if (major) {
    free_blocks.n = 0;
    for (size_t i = old_blocks; i--;) {
      if (state[i] == FROM) state[i] = UNUSED;
      if (state[i] != USED) push(&free_blocks, i);
    }
    large_sweep();
    sweep_threads();
    size_t live = old_used * BLOCK + large_bytes;
    old_limit = live * 2 > KEEP ? live * 2 : KEEP;
    // Give back what will not be needed soon.
    size_t spare_from = old_limit / BLOCK;
    for (size_t i = 0; i < free_blocks.n && free_blocks.n - i > spare_from; i++)
      if (state[free_blocks.v[i]] != GIVEN_BACK) {
        give_back(OLD + free_blocks.v[i] * BLOCK, BLOCK);
        state[free_blocks.v[i]] = GIVEN_BACK;
      }
  }
  large_scanned = large_n;
  for (size_t i = 0; i < mapped.n; i++) map_of[mapped.v[i]] = 0;
  mapped.n = 0, map_count = 0;

  clear(aged_at, aged_end);
  aged_at = aged_end = 0;
  for (size_t b = 0; b < young_blocks; b++) marks[b] >>= 2;
  pinned.n = 0;

  if (!major && nursery_size < NURSERY_MOST && copied > nursery_size / 32) nursery_size *= 2;
  // Deep stacks and many pinned objects are looked at in every collection, so
  // make collections rarer in proportion.
  size_t want = gc_stress ? 64 * 1024 : nursery_size, deep = 4 * (stack_bytes() + pinned_bytes);
  if (want < deep) want = deep;
  size_t room = 0;
  for (size_t i = 0; i < gaps.n; i += 2) room += gaps.v[i + 1] - gaps.v[i];
  for (size_t b = 0; b < young_blocks; b++)
    if (!marks[b]) {
      clear(block_start(b), block_start(b + 1));
      room += BLOCK;
    }
  while (room < want) {
    grow(&nursery, (young_blocks + 1) * BLOCK);
    clear(block_start(young_blocks), block_start(young_blocks + 1));
    young_blocks++, room += BLOCK;
  }
  budget = want, next_block = 0;
  hs_heap.at = real_limit = 0, hs_heap.limit = 0;
  if (gc_stats) gc_time += now() - t0;
  if (gc_stats > 1)
    fprintf(stderr, "%s: copied %zu KB, stacks %zu KB, pinned %zu KB, old %zu KB, nursery %zu KB, next after %zu KB\n", major ? "full" : "small",
            copied >> 10, stack_bytes() >> 10, pinned_bytes >> 10, old_used * BLOCK >> 10, young_blocks * BLOCK >> 10, want >> 10);
  major ? gc_major++ : gc_minor++;
}
// Moves on to the next free piece of the nursery.
static int next_piece(void) {
  clear(hs_heap.at, real_limit);
  char *from = 0, *to = 0;
  while (next_block < young_blocks && marks[next_block]) next_block++;
  if (budget && next_block < young_blocks) {
    from = block_start(next_block++), to = from + BLOCK;
  } else if (budget && next_gap < gaps.n) {
    from = (char *)gaps.v[next_gap], to = (char *)gaps.v[next_gap + 1];
    next_gap += 2;
  }
  hs_heap.at = from, real_limit = to, hs_heap.limit = to;
  size_t n = to - from;
  budget -= n < budget ? n : budget;
  allocated += n;
  return from != 0;
}
static void run_dead_finals(void);
static void collect_now(int all_of_it) {
  // Registers that calls preserve may hold pointers.
  __builtin_unwind_init();
  collect(all_of_it);
  run_dead_finals();
  __asm__ volatile("" : : : "memory");
}

// Small arrays of bytes that must not move share a large object, which lives as
// long as any of them.
static P big_alloc(W n);
// Data begins after two words, at a multiple of `align`.
static P pinned_alloc(W n, W align) {
  for (;;) {
    char *p = (char *)((((U)pinned_at + 16 + align - 1) & -align) - 16);
    if (pinned_at && p + n * 8 <= pinned_end) {
      pinned_at = p + n * 8;
      return (P)p;
    }
    W size = n + align / 8 + 4;
    if (size > BIGGEST) {
      P q = big_alloc(size);
      *q = BYTES;
      return (P)((((U)q + 32 + align - 1) & -align) - 16);
    }
    P q = big_alloc(BLOCK / 8);
    *q = BYTES;
    pinned_at = (char *)(q + 1), pinned_end = (char *)q + BLOCK;
  }
}

volatile sig_atomic_t hs_tick;  // read by loops as well
#define tick hs_tick
static void preempt(void);
static int held;
static P big_alloc(W n) {
  size_t bytes = old_used * BLOCK + large_bytes + n * 8;
  if (bytes > old_limit) {
    collect_now(1);
    bytes = old_used * BLOCK + large_bytes + n * 8;
    if (bytes > old_limit) old_limit = bytes + KEEP;
  }
  return large_alloc(n);
}
static P alloc(W n) {
  if (n > BIGGEST) return big_alloc(n);
  for (;;) {
    char *p = hs_heap.at;
    if (p && p + n * 8 <= real_limit) {
      hs_heap.at = p + n * 8;
      return (P)p;
    }
    if (!next_piece()) collect_now(0);
  }
}
// SHSC_GC_STATS=3 prints who allocates: the caller of `hs_fill`, seen once in a
// block of 32 KB. `tools/prof.py -a` puts names to the addresses.
static struct { U at; size_t n; } *allocators;
static __attribute__((noinline)) void count_allocator(void) {
  W *f = __builtin_frame_address(0);
  U at = ((W *)((W *)f[0])[0])[1];
  if (!allocators) allocators = calloc(1 << 16, sizeof *allocators);
  U i = at >> 2 & 0xffff;
  while (allocators[i].n && allocators[i].at != at) i = (i + 1) & 0xffff;
  allocators[i].at = at, allocators[i].n++;
}
// The slow way to allocate: no room, or the timer has fired.
W hs_refill(W n) {
  int e = errno;  // C code may have set it, and Haskell code may ask for it
  if (gc_stats == 3 && !tick) count_allocator();
  if (tick && !held) preempt();
  hs_heap.limit = real_limit;
  // All registers that may hold something of the caller are saved in this frame.
  // What is called from here has only addresses of blocks and the like, which
  // would keep alive what happens to begin there.
  __builtin_unwind_init();
  scan_from = __builtin_frame_address(0);
  P p = alloc(n);
  scan_from = 0;
  errno = e;
  return (W)p;
}
// Bytes or numbers without pointers.
static P alloc_bytes(W n) {
  P p = alloc(n);
  *p = BYTES | (n <= BIGGEST ? n << 8 : 0);
  return p;
}
static void stop_allocation(void) { hs_heap.limit = 0; }

static void *table(size_t bytes) {
  void *p = mmap(0, bytes, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (p == MAP_FAILED) die("cannot reserve memory for the heap", 1);
  return p;
}
static void gc_report(void) {
  fprintf(stderr, "%zu small and %zu full collections, %.3f s; old generation %zu MB, large objects %zu MB, nursery %zu MB; allocated %zu MB\n",
          gc_minor, gc_major, gc_time / 1e9, old_used * BLOCK >> 20, large_bytes >> 20, young_blocks * BLOCK >> 20, (size_t)allocated >> 20);
  if (allocators)
    for (size_t i = 0; i < 1 << 16; i++)
      if (allocators[i].n) fprintf(stderr, "allocates %lx %zu\n", (long)(allocators[i].at - (U)hs_refill), allocators[i].n);
}
static void gc_init(void) {
  if (getenv("SHSC_GC_STRESS")) gc_stress = atoi(getenv("SHSC_GC_STRESS"));
  if (getenv("SHSC_GC_STATS")) gc_stats = atoi(getenv("SHSC_GC_STATS"));
  if (gc_stats) atexit(gc_report);
  reserve(&nursery), reserve(&olds), reserve(&larges), reserve(&threadmem);
  state = table(OLD_BLOCKS);
  marks = table((1ul << REGION) / BLOCK);
  map_of = table((3ul << REGION) / BLOCK * 4);
  large_at = table((2ul << REGION) / PAGE * 4);
  young_blocks = (gc_stress ? 64 * 1024 : nursery_size) / BLOCK;
  grow(&nursery, young_blocks * BLOCK);
  for (size_t b = 0; b < young_blocks; b++) clear(block_start(b), block_start(b + 1));
  budget = young_blocks * BLOCK;
}

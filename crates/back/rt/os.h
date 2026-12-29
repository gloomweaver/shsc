// What differs between Linux and macOS.

#if defined __APPLE__

// C names have an underscore in front in assembly.
#define SYM(name) "_" #name
// Addresses from 64 to 448 GB belong to the graphics driver, so the heap's
// regions are counted from here. `clif.rs` and `c.rs` have the same number.
#define FIRST_REGION 256ul
// Without it, `mmap` takes the address for a wish; the caller looks at the result.
#define MAP_FIXED_NOREPLACE 0
#define PAGE_OF_SYSTEM 16384ul
extern char data_start[] __asm__("segment$start$__DATA"), data_end[] __asm__("segment$end$__DATA");
// Tables that `frames.rs` makes.
#define FRAMES_START __asm__("section$start$__DATA$__hs_frames")
#define FRAMES_END __asm__("section$end$__DATA$__hs_frames")

// Memory that is not needed for now. It stays reserved and reads as zero.
static void give_back(char *p, size_t n) {
  char *from = (char *)(((uintptr_t)p + PAGE_OF_SYSTEM - 1) & ~(PAGE_OF_SYSTEM - 1));
  char *to = (char *)((uintptr_t)(p + n) & ~(PAGE_OF_SYSTEM - 1));
  if (p < from) memset(p, 0, (from < p + n ? from : p + n) - p);
  if (from >= to) return;
  if (to < p + n) memset(to, 0, p + n - to);
  mmap(from, to - from, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE | MAP_FIXED, -1, 0);
}

// Memory is never writable and executable at the same time here.
#define PROT_CODE (PROT_READ | PROT_WRITE)
static int protect_code(char *p, size_t n, int prot) {
  char *from = (char *)((uintptr_t)p & ~(PAGE_OF_SYSTEM - 1));
  char *to = (char *)(((uintptr_t)p + n + PAGE_OF_SYSTEM - 1) & ~(PAGE_OF_SYSTEM - 1));
  return mprotect(from, to - from, prot);
}
static int open_code(char *p, size_t n) { return protect_code(p, n, PROT_READ | PROT_WRITE); }
static int close_code(char *p, size_t n) { return protect_code(p, n, PROT_READ | PROT_EXEC); }

#else

#define SYM(name) #name
#define FIRST_REGION 0ul
extern char __data_start[], _end[];
#define data_start __data_start
#define data_end _end
#define FRAMES_START __asm__("__start_hs_frames") __attribute__((weak))
#define FRAMES_END __asm__("__stop_hs_frames") __attribute__((weak))
static void give_back(char *p, size_t n) { madvise(p, n, MADV_DONTNEED); }
#define PROT_CODE (PROT_READ | PROT_WRITE | PROT_EXEC)
static int open_code(char *p, size_t n) { return 0; }
static int close_code(char *p, size_t n) { return 0; }

#endif

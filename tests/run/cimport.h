#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define WIDTH 640
#define BIG 0xFFFFFFFFFFFFFFFFull
#define NEGATIVE (-5)
#define RATIO 0.5f
#define NAME "shim \"quoted\""
#define half 2
#define NOTHING
#define SQUARE(x) ((x) * (x))
#define NOWHERE ((void *)0)
#define LAST ((callback)-1)

typedef enum { RED, GREEN = 5, BLUE } Paint;
enum { UNNAMED = 77 };
enum level { low = -1, high = 1 };

typedef struct { float x, y; } Vec;
typedef struct Item {
    char tag;         // one byte
    bool on;
    int64_t count;
    Vec at;
    int nums[3];
    short grid[2][2];
    Paint paint;
    const char *label;
    struct Item *next;
} Item;
#define ORIGIN (Vec){ 1, 2 }

union either { int i; double d; };
struct bits { unsigned a : 3, b : 5; };
struct hidden;
typedef struct hidden *Hidden;

typedef int (*callback)(int, void *);
typedef struct { callback run; } Ops;

/** Adds the parts. */
static inline Vec vec_add(Vec a, Vec b) { return (Vec){ a.x + b.x, a.y + b.y }; }
static inline Item bump(Item i) { i.count++; i.on = !i.on; i.nums[2] = i.nums[0] + i.nums[1]; i.grid[1][0] *= 2; i.paint = BLUE; return i; }
static inline int length(const char *s) { return strlen(s); }
static inline int Length(const char *s) { return -1; }
static inline int apply(callback f, int n) { return f(n, 0) + 1; }
static inline bool not(bool b) { return !b; }
static inline unsigned long long top(void) { return ~0ull; }
static inline int sum(int n, ...) { return n; }
static inline void set(int *type, int where) { *type = where; }
static inline double through(union either *e) { return e->d; }
static inline Hidden none(void) { return 0; }
static inline long double wide(long double x) { return x; }
static inline signed char small(signed char c, unsigned short s) { return c + s; }
static inline int call_ops(Ops o, int n) { return o.run(n, 0); }
static inline int is_null(void *p) { return !p; }
static inline int is_last(callback f) { return f == LAST; }

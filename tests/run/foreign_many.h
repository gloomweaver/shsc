// More arguments than there are registers for.
#include <stdint.h>
#include <stdio.h>
typedef int64_t L;
static inline L many(int a, int b, int c, int d, int e, int f, int g, int h, signed char i, short j, int k, uint8_t l, L m, _Bool n, int o, double x) {
    printf("%d %d %d %d %d %d %d %d | %d %d %d %d %ld %d %d | %g\n", a, b, c, d, e, f, g, h, i, j, k, l, (long)m, n, o, x);
    fflush(stdout);
    return i + j + k + l + m + n + o;
}
static inline float floats(float a, float b, float c, float d, float e, float f, float g, float h, float i, float j, double k, float l) {
    return a + b * 2 + c + d + e + f + g + h + i * 10 + j * 100 + k * 1000 + l * 10000;
}
typedef L (*back)(int, int, int, int, int, int, int, int, signed char, short, int, uint8_t, L, int, double);
static inline L call_back(back f) { return f(1, 2, 3, 4, 5, 6, 7, 8, -9, 10, -11, 250, 1L << 40, -13, 0.5); }
typedef float (*fback)(float, float, float, float, float, float, float, float, float, float, double, float);
static inline float call_floats(fback f) { return f(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12); }

// What `tests/ffi/library*.kl` call. See `tests/ffi.rs`.
#include <stdint.h>
#include <stdarg.h>
#include <string.h>
#ifdef _WIN32
#define API __declspec(dllexport)
#else
#define API
#endif
typedef struct { double x, y; } Point;
typedef struct { float r, g, b; } Color;
typedef struct { int8_t a; uint16_t b; float c; } Small;
typedef struct { Point from, to; int64_t id; } Line;
typedef struct { double d; int64_t l; } Mixed;
typedef struct { int32_t v; } One;
typedef struct { float a, b, c, d; } Four;
API Point point_add(Point a, Point b) { Point r = { a.x + b.x, a.y + b.y }; return r; }
API Color color_scale(Color c, float by) { Color r = { c.r * by, c.g * by, c.b * by }; return r; }
API Small small_next(Small s) { s.a--; s.b++; s.c *= 2; return s; }
API Line line_turn(int32_t skip, Line l, double by) { Line r = { l.to, l.from, l.id + skip }; r.from.x += by; return r; }
API Mixed mixed_swap(Mixed m) { Mixed r = { (double)m.l, (int64_t)m.d }; return r; }
API One one_more(One o) { o.v++; return o; }
API double many(int a, int b, int c, int d, int e, int f, int8_t g, int16_t h, int32_t i, int8_t j,
  Mixed m, double x1, float x2, double x3, double x4, double x5, double x6, double x7, Four q, float x8, float x9, Line l, One o) {
  return a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i + 10*j + m.d + 11*m.l + x1 + 2*x2 + 3*x3 + 4*x4 + 5*x5 + 6*x6 + 7*x7
   + q.a + 2*q.b + 3*q.c + 4*q.d + 8*x8 + 9*x9 + l.from.x + 2*l.to.y + 3*l.id + 4*o.v; }
API double sum_of(const char *kinds, ...) {
  va_list args; double sum = 0; va_start(args, kinds);
  for (; *kinds; kinds++) switch (*kinds) {
    case 'i': sum += va_arg(args, int); break;
    case 'l': sum += (double)va_arg(args, int64_t); break;
    case 'd': sum += va_arg(args, double); break;
    case 'p': { Point p = va_arg(args, Point); sum += p.x * p.y; break; }
  }
  va_end(args); return sum; }
API uint8_t u8(uint8_t x) { return x + 1; }
API int8_t i8(int8_t x) { return x - 1; }
API uint16_t u16(uint16_t x) { return x + 1; }
API int16_t i16(int16_t x) { return x - 1; }
API uint32_t u32(uint32_t x) { return x + 1; }
API uint64_t u64(uint64_t x) { return x + 1; }
API float half(float x) { return x / 2; }
API double apply(double (*f)(int32_t, float, const char *, double, int64_t, int8_t, int32_t, int32_t, int32_t, uint8_t), int n) {
  double s = 0; for (int i = 0; i < n; i++) s += f(i, 0.5f, "text", 1.25, 1LL << 40, -3, 7, 8, -9, 200); return s; }
API float apply_float(float (*f)(float)) { return f(1.5f) + 1; }
API void each(int n, void (*f)(int32_t)) { for (int i = 0; i < n; i++) f(i); }
API int32_t with_text(const char *text, int32_t (*f)(int32_t), const char *more) { int32_t r = f(1); return r * 100 + (text[0] - '0') * 10 + (more[0] - '0'); }
static int32_t (*kept)(int32_t);
API int64_t utf8_length(const char *s) { return s ? (int64_t)strlen(s) : -1; }
API const char *inside(const char *text, int32_t offset) { return text + offset; }
API int32_t nested_strings(const char *first, int32_t (*call)(int32_t), const char *second) {
    int32_t n = call(1);
    return n + (int32_t)strlen(first) + (int32_t)strlen(second);
}
API void keep(int32_t (*f)(int32_t)) { kept = f; }
API int32_t call_kept(int32_t x) { return kept(x); }
// Functions that are found at run time.
API void *address_of(int which) {
  void *all[] = { (void *)line_turn, (void *)many, (void *)sum_of, (void *)call_kept, (void *)small_next, (void *)half };
  return all[which]; }

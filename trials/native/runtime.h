// The part of a native dotelm that is written by hand: memory, texts, lists, whole numbers.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
typedef int64_t V;
typedef struct { V n; uint16_t d[]; } S;
#define P(v) ((V*)(v))
#define TX(v) ((S*)(v))
#define BOX(v) ((uint64_t)(v) >= 4096)
#define likely(x) __builtin_expect(!!(x), 1)
#define unlikely(x) __builtin_expect(!!(x), 0)
// Memory is taken in a row and given back all at once: nothing is freed one by one.
#define CHUNK (1 << 20)
static V *hp, *he; static V** chunks; static size_t nchunks, cap, cur; static size_t mapped;
static __attribute__((noinline)) V* grow(size_t n) {
  if (n > CHUNK / 8) { V* big = malloc(n * 8 + 8); mapped += n * 8; return big; } // Kept until the end; no text of the race needs it.
  if (cur == nchunks) {
    if (nchunks == cap) chunks = realloc(chunks, (cap = cap ? cap * 2 : 16) * sizeof(V*));
    chunks[nchunks++] = malloc(CHUNK * 8); mapped += CHUNK * 8;
  }
  hp = chunks[cur++]; he = hp + CHUNK;
  V* p = hp; hp += n; return p;
}
static inline V* al(size_t n) { V* p = hp; if (unlikely((size_t)(he - hp) < n)) return grow(n); hp = p + n; return p; }
typedef struct { V *hp, *he; size_t cur; } Mark;
static Mark mark(void) { return (Mark){ hp, he, cur }; }
static void drop(Mark m) { hp = m.hp; he = m.he; cur = m.cur; }
static __attribute__((noreturn, cold)) void fault(const char* what) { fprintf(stderr, "fault: %s\n", what); exit(3); }
static inline V add(V a, V b) { V r; if (unlikely(__builtin_add_overflow(a, b, &r))) fault("overflow in +"); return r; }
static inline V sub(V a, V b) { V r; if (unlikely(__builtin_sub_overflow(a, b, &r))) fault("overflow in -"); return r; }
static inline V mul(V a, V b) { V r; if (unlikely(__builtin_mul_overflow(a, b, &r))) fault("overflow in *"); return r; }
static inline V idiv(V a, V b) { if (b == 0) return 0; if (b == -1) return sub(0, a); return a / b; }
static inline V modby(V by, V n) { if (by == 0) fault("modBy 0"); if (by == -1) return 0; V l = n % by; return l != 0 && (l ^ by) < 0 ? l + by : l; }
static inline double fl(V v) { double d; memcpy(&d, &v, 8); return d; }
static inline V vf(double d) { V v; memcpy(&v, &d, 8); return v; }
static inline V whole(double d) { if (!(d >= -9223372036854775808.0 && d < 9223372036854775808.0)) fault("too large for Int"); return (V)d; }
static inline V cons(V h, V t) { V* p = al(2); p[0] = h; p[1] = t; return (V)p; }
static V reverse(V l) { V r = 0; while (l) { r = cons(P(l)[0], r); l = P(l)[1]; } return r; }
static const S empty_text = { 0 };
static S* text(V n) { S* s = (S*)al(1 + (n * 2 + 7) / 8); s->n = n; return s; }
static V slice(V from, V to, V t) {
  V n = TX(t)->n;
  if (from < 0) from += n; if (to < 0) to += n;
  from = from < 0 ? 0 : from > n ? n : from; to = to < 0 ? 0 : to > n ? n : to;
  if (from >= to) return (V)&empty_text;
  S* s = text(to - from); const uint16_t* a = TX(t)->d + from; uint16_t* b = s->d; V k = to - from;
  if (k <= 32) { for (V i = 0; i < k; i++) b[i] = a[i]; } else memcpy(b, a, k * 2);
  return (V)s;
}
static V append(V a, V b) { S* s = text(TX(a)->n + TX(b)->n); memcpy(s->d, TX(a)->d, TX(a)->n * 2); memcpy(s->d + TX(a)->n, TX(b)->d, TX(b)->n * 2); return (V)s; }
static inline V text_eq(V a, V b) { return a == b || (TX(a)->n == TX(b)->n && memcmp(TX(a)->d, TX(b)->d, TX(a)->n * 2) == 0); }
static inline V char_at(const S* s, V i, V* len) {
  uint16_t u = s->d[i]; *len = 1;
  if (likely(u < 0xD800 || u > 0xDFFF)) return u;
  if (u < 0xDC00 && i + 1 < s->n && s->d[i + 1] >= 0xDC00 && s->d[i + 1] <= 0xDFFF) { *len = 2; return 0x10000 + ((u - 0xD800) << 10) + (s->d[i + 1] - 0xDC00); }
  return 0xFFFD;
}
static V characters(V t) { V n = TX(t)->n, c = n; const uint16_t* d = TX(t)->d; for (V i = 1; i < n; i++) c -= (d[i] >> 10) == 0x37 && (d[i - 1] >> 10) == 0x36; return c; }
// A function value: code, how many it still takes, how many it holds, those.
typedef V (*F)(V*);
static V ap(V f, V n, V* a) {
  while (n) {
    V* c = P(f); V need = c[1], held = c[2];
    if (n < need) { V* r = al(3 + held + n); r[0] = c[0]; r[1] = need - n; r[2] = held + n; memcpy(r + 3, c + 3, held * 8); memcpy(r + 3 + held, a, n * 8); return (V)r; }
    V all[held + need]; memcpy(all, c + 3, held * 8); memcpy(all + held, a, need * 8);
    f = ((F)c[0])(all); a += need; n -= need;
  }
  return f;
}
static V text_foldl(V f, V state, V t) { V len; for (V i = 0; i < TX(t)->n; i += len) { V a[2] = { char_at(TX(t), i, &len), state }; state = ap(f, 2, a); } return state; }
static const V no_items = 0;
static V from_list(V most, V l) { V n = 0; for (V r = l; r && n < most; r = P(r)[1]) n++; V* s = al(1 + n); s[0] = n; for (V i = 0; i < n; i++) { s[1 + i] = P(l)[0]; l = P(l)[1]; } V* t = al(2); t[0] = (V)s; t[1] = l; return (V)t; }
static inline V item(V i, V a) { if (unlikely((uint64_t)i >= (uint64_t)P(a)[0])) fault("no such item"); return P(a)[1 + i]; }
static V copy_text(V a) { V n = TX(a)->n; if (!n) return (V)&empty_text; S* s = text(n); memcpy(s->d, TX(a)->d, n * 2); return (V)s; }

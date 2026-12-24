// What is written by hand for every program in C: memory, whole numbers, texts, function values and lists.
// `Native.elm` writes the rest. A value takes one word: a number, or the address of its parts.
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>

typedef int64_t V;
typedef struct { V n; uint16_t d[]; } S; // A text: its length and its UTF-16 units.

#define P(v) ((V*)(v))
#define TX(v) ((S*)(v))
#define BOX(v) ((uint64_t)(v) >= 4096) // An address, and not the number of a case.
#define likely(x) __builtin_expect(!!(x), 1)
#define unlikely(x) __builtin_expect(!!(x), 0)

static __attribute__((noreturn, cold)) void fault(const char* what) {
  fprintf(stderr, "fault: %s\n", what);
  exit(3);
}

// MEMORY
// It is taken in a row and never given back piece by piece. A function with a work area of its own takes from there,
// and all of that is given back at once when its result has been copied out.

#define CHUNK (1 << 20)
#define WORK ((size_t)1 << 36)
static V *next_free, *free_end, *kept_free, *kept_end, *work;
static int working;

static __attribute__((noinline)) V* grow(size_t n) {
  if (working) fault("the work area is full");
  size_t size = n > CHUNK / 8 ? n : CHUNK;
  V* made = malloc(size * 8);
  if (!made) fault("out of memory");
  if (size == n) return made;
  next_free = made + n;
  free_end = made + size;
  return made;
}

static inline V* al(size_t n) {
  V* made = next_free;
  if (unlikely((size_t)(free_end - made) < n)) return grow(n);
  next_free = made + n;
  return made;
}

// The area is one row of addresses, so an address says by itself whether it is in there.
#define INWORK(v) ((uint64_t)((v) - (V)work) < WORK)

static void enter(void) {
  if (!work) {
    work = mmap(0, WORK, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
    if (work == MAP_FAILED) fault("no room for a work area");
  }
  kept_free = next_free;
  kept_end = free_end;
  next_free = work;
  free_end = work + WORK / 8;
  working = 1;
}

static void leave(void) {
  next_free = kept_free;
  free_end = kept_end;
  working = 0;
}

// NUMBERS

static inline V add(V a, V b) {
  V r;
  if (unlikely(__builtin_add_overflow(a, b, &r))) fault("overflow in +");
  return r;
}

static inline V sub(V a, V b) {
  V r;
  if (unlikely(__builtin_sub_overflow(a, b, &r))) fault("overflow in -");
  return r;
}

static inline V mul(V a, V b) {
  V r;
  if (unlikely(__builtin_mul_overflow(a, b, &r))) fault("overflow in *");
  return r;
}

static inline V idiv(V a, V b) {
  if (b == 0) return 0;
  return b == -1 ? sub(0, a) : a / b;
}

static inline V modby(V by, V n) {
  if (by == 0) fault("modBy 0");
  if (by == -1) return 0;
  V rest = n % by;
  return rest != 0 && (rest ^ by) < 0 ? rest + by : rest;
}

static inline double fl(V v) {
  double d;
  memcpy(&d, &v, 8);
  return d;
}

static inline V vf(double d) {
  V v;
  memcpy(&v, &d, 8);
  return v;
}

// A half goes up, also below zero.
static inline double rounded(double d) {
  double below = floor(d);
  return d - below >= 0.5 ? below + 1 : below;
}

static inline V whole(double d) {
  if (!(d >= -9223372036854775808.0 && d < 9223372036854775808.0)) fault("too large for Int");
  return (V)d;
}

// FUNCTION VALUES
// Code, how many arguments it still takes, how many it holds, and those.

typedef V (*F)(V*);

static V ap(V f, V n, V* a) {
  while (n) {
    V* c = P(f);
    V need = c[1], held = c[2];
    if (n < need) {
      V* r = al(3 + held + n);
      r[0] = c[0];
      r[1] = need - n;
      r[2] = held + n;
      memcpy(r + 3, c + 3, held * 8);
      memcpy(r + 3 + held, a, n * 8);
      return (V)r;
    }
    V all[held + need];
    memcpy(all, c + 3, held * 8);
    memcpy(all + held, a, need * 8);
    f = ((F)c[0])(all);
    a += need;
    n -= need;
  }
  return f;
}

// TEXTS

static const S empty_text = { 0 };

static S* text(V n) {
  S* s = (S*)al(1 + (n * 2 + 7) / 8);
  s->n = n;
  return s;
}

static V copy_text(V a) {
  V n = TX(a)->n;
  if (!n) return (V)&empty_text;
  S* s = text(n);
  memcpy(s->d, TX(a)->d, n * 2);
  return (V)s;
}

static V slice(V from, V to, V t) {
  V n = TX(t)->n;
  if (from < 0) from += n;
  if (to < 0) to += n;
  from = from < 0 ? 0 : from > n ? n : from;
  to = to < 0 ? 0 : to > n ? n : to;
  if (from >= to) return (V)&empty_text;
  V count = to - from;
  S* s = text(count);
  const uint16_t* source = TX(t)->d + from;
  if (count <= 32)
    for (V i = 0; i < count; i++) s->d[i] = source[i];
  else
    memcpy(s->d, source, count * 2);
  return (V)s;
}

static V append(V a, V b) {
  S* s = text(TX(a)->n + TX(b)->n);
  memcpy(s->d, TX(a)->d, TX(a)->n * 2);
  memcpy(s->d + TX(a)->n, TX(b)->d, TX(b)->n * 2);
  return (V)s;
}

static inline V text_eq(V a, V b) {
  return a == b || (TX(a)->n == TX(b)->n && memcmp(TX(a)->d, TX(b)->d, TX(a)->n * 2) == 0);
}

// 0, 1 or 2 for less, equal or greater, as the cases of Order.
static V text_compare(V a, V b) {
  const S *x = TX(a), *y = TX(b);
  V n = x->n < y->n ? x->n : y->n;
  for (V i = 0; i < n; i++)
    if (x->d[i] != y->d[i]) return x->d[i] < y->d[i] ? 0 : 2;
  return x->n == y->n ? 1 : x->n < y->n ? 0 : 2;
}

// The letter at a place, and how many units it takes. Half of a pair becomes the replacement character.
static inline V char_at(const S* s, V i, V* taken) {
  uint16_t u = s->d[i];
  *taken = 1;
  if (likely(u < 0xD800 || u > 0xDFFF)) return u;
  if (u < 0xDC00 && i + 1 < s->n && s->d[i + 1] >= 0xDC00 && s->d[i + 1] <= 0xDFFF) {
    *taken = 2;
    return 0x10000 + ((u - 0xD800) << 10) + (s->d[i + 1] - 0xDC00);
  }
  return 0xFFFD;
}

static inline V put_char(uint16_t* d, V c) {
  if (c <= 0xFFFF) {
    d[0] = c;
    return 1;
  }
  d[0] = 0xD800 + ((c - 0x10000) >> 10);
  d[1] = 0xDC00 + ((c - 0x10000) & 0x3FF);
  return 2;
}

static V characters(V t) {
  V n = TX(t)->n, count = n;
  const uint16_t* d = TX(t)->d;
  for (V i = 1; i < n; i++) count -= (d[i] >> 10) == 0x37 && (d[i - 1] >> 10) == 0x36;
  return count;
}

static V text_cons(V c, V t) {
  S* s = text(TX(t)->n + (c > 0xFFFF ? 2 : 1));
  V at = put_char(s->d, c);
  memcpy(s->d + at, TX(t)->d, TX(t)->n * 2);
  return (V)s;
}

static V text_foldl(V f, V state, V t) {
  V taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V given[2] = { char_at(TX(t), i, &taken), state };
    state = ap(f, 2, given);
  }
  return state;
}

static V text_any(V f, V t, V wanted) {
  V taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V given[1] = { char_at(TX(t), i, &taken) };
    if (ap(f, 1, given) == wanted) return 1;
  }
  return 0;
}

static V text_int(V v) {
  char digits[24];
  int n = snprintf(digits, 24, "%lld", (long long)v);
  S* s = text(n);
  for (int i = 0; i < n; i++) s->d[i] = digits[i];
  return (V)s;
}

static V text_of(V l) {
  V n = 0;
  for (V r = l; r; r = P(r)[1]) n += P(r)[0] > 0xFFFF ? 2 : 1;
  S* s = text(n);
  V at = 0;
  for (V r = l; r; r = P(r)[1]) at += put_char(s->d + at, P(r)[0]);
  return (V)s;
}

static V join(V between, V l) {
  if (!l) return (V)&empty_text;
  V n = -TX(between)->n;
  for (V r = l; r; r = P(r)[1]) n += TX(P(r)[0])->n + TX(between)->n;
  S* s = text(n);
  uint16_t* d = s->d;
  for (V r = l; r; r = P(r)[1]) {
    S* item = TX(P(r)[0]);
    memcpy(d, item->d, item->n * 2);
    d += item->n;
    if (P(r)[1]) {
      memcpy(d, TX(between)->d, TX(between)->n * 2);
      d += TX(between)->n;
    }
  }
  return (V)s;
}

// LISTS
// The empty list is 0. Any other has its first item and the rest.

static inline V cons(V first, V rest) {
  V* p = al(2);
  p[0] = first;
  p[1] = rest;
  return (V)p;
}

static V reverse(V l) {
  V r = 0;
  for (; l; l = P(l)[1]) r = cons(P(l)[0], r);
  return r;
}

static V list_length(V l) {
  V n = 0;
  for (; l; l = P(l)[1]) n++;
  return n;
}

static V fold(V f, V state, V l) {
  for (; l; l = P(l)[1]) {
    V given[2] = { P(l)[0], state };
    state = ap(f, 2, given);
  }
  return state;
}

// These make a list from its start: `last` is where the address of the next part goes.
static V list_map(V f, V l) {
  V first = 0, *last = &first;
  for (; l; l = P(l)[1]) {
    V given[1] = { P(l)[0] };
    V* p = P(cons(ap(f, 1, given), 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V list_filter(V f, V l) {
  V first = 0, *last = &first;
  for (; l; l = P(l)[1]) {
    V given[1] = { P(l)[0] };
    if (!ap(f, 1, given)) continue;
    V* p = P(cons(P(l)[0], 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V list_append(V a, V b) {
  V first = b, *last = &first;
  for (; a; a = P(a)[1]) {
    V* p = P(cons(P(a)[0], b));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V map2(V f, V a, V b) {
  V first = 0, *last = &first;
  for (; a && b; a = P(a)[1], b = P(b)[1]) {
    V given[2] = { P(a)[0], P(b)[0] };
    V* p = P(cons(ap(f, 2, given), 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

// Sorts by a key of each item. Items with equal keys stay in their order.
static V sort_by(V f, V l, V (*order)(V, V)) {
  size_t n = list_length(l), at = 0;
  if (n < 2) return l;
  V(*rows)[2] = malloc(n * 32);
  if (!rows) fault("out of memory");
  V(*from)[2] = rows, (*to)[2] = rows + n;
  for (V r = l; r; r = P(r)[1], at++) {
    V given[1] = { P(r)[0] };
    from[at][0] = ap(f, 1, given);
    from[at][1] = P(r)[0];
  }
  for (size_t width = 1; width < n; width *= 2) {
    for (size_t start = 0; start < n; start += 2 * width) {
      size_t middle = start + width < n ? start + width : n;
      size_t end = middle + width < n ? middle + width : n;
      size_t left = start, right = middle;
      for (size_t k = start; k < end; k++) {
        int takes_left = left < middle && (right >= end || order(from[left][0], from[right][0]) < 2);
        memcpy(to[k], takes_left ? from[left++] : from[right++], 16);
      }
    }
    V(*other)[2] = from;
    from = to;
    to = other;
  }
  V r = 0;
  for (size_t k = n; k-- > 0;) r = cons(from[k][1], r);
  free(rows);
  return r;
}

// ROWS OF ITEMS, for arrays: how many there are, and those.

static const V no_items = 0;

static V from_list(V most, V l) {
  V n = 0;
  for (V r = l; r && n < most; r = P(r)[1]) n++;
  V* row = al(1 + n);
  row[0] = n;
  for (V i = 1; i <= n; i++, l = P(l)[1]) row[i] = P(l)[0];
  V* both = al(2);
  both[0] = (V)row;
  both[1] = l;
  return (V)both;
}

static inline V item(V i, V row) {
  if (unlikely((uint64_t)i >= (uint64_t)P(row)[0])) fault("no such item");
  return P(row)[1 + i];
}

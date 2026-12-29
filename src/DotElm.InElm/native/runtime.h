// What is written by hand for every program in C: memory, whole numbers, texts, function values and lists.
// `Native.elm` writes the rest. A value takes one word: a number, or the address of its parts.
#define _GNU_SOURCE
#include <limits.h>
#include <math.h>
#include <stdarg.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#ifdef _WIN32
#include "on_windows.h"
#else
#include <pthread.h>
#include <sched.h>
#include <sys/mman.h>
#include <sys/resource.h>
#endif

typedef int64_t V;
typedef struct { V n; uint16_t d[]; } S; // A text: its length and its UTF-16 units.

#define P(v) ((V*)(v))
#define TX(v) ((S*)(v))
#define BOX(v) ((uint64_t)(v) >= 4096) // An address, and not the number of a case.
#define likely(x) __builtin_expect(!!(x), 1)
#define unlikely(x) __builtin_expect(!!(x), 0)
// `gcc -O1` inlines late otherwise, after it has looked for constants, and then really divides by a number it knows.
#define ALWAYS inline __attribute__((always_inline))

// The items of one list may be done by several threads. `places` has the item that each of them is at, and `place` the
// one of this thread, or -1.
#define MOST_THREADS 64
static _Atomic V places[MOST_THREADS];
static int threads;
static __thread V place = -1;

// Waits until all items before this one are done. What can be seen from outside comes in the order of the items.
static __attribute__((noinline, cold)) void wait_for_turn(void) {
  for (int i = 0; place >= 0 && i < threads; i++)
    while (atomic_load(&places[i]) < place) usleep(20);
}

static __attribute__((noreturn, cold)) void fault(const char* what) {
  wait_for_turn();
  fprintf(stderr, "fault: %s\n", what);
  exit(3);
}

// The same words as in .NET. `at` is the file with line and column, a space and the definition, or 0 when nobody knows.
static __attribute__((noreturn, cold, format(printf, 4, 5))) void fault_at(
    const char* at, const char* code, const char* expected, const char* found, ...) {
  wait_for_turn();
  const char* name = at ? strrchr(at, ' ') : 0;
  if (name) fprintf(stderr, "%.*s: ", (int)(name - at), at);
  fprintf(stderr, "%s: expected %s; found ", code, expected);
  va_list values;
  va_start(values, found);
  vfprintf(stderr, found, values);
  va_end(values);
  if (name) fprintf(stderr, " (in %s)", name + 1);
  fputc('\n', stderr);
  exit(3);
}

#define INT_LIMITS "an Int between -9223372036854775808 and 9223372036854775807"

static __attribute__((noreturn, cold, noinline)) void overflow(V a, const char* sign, V b, const char* at) {
  fault_at(at, "F001", INT_LIMITS, "%lld %s %lld. Use smaller numbers, or a Float.", (long long)a, sign,
           (long long)b);
}

static __attribute__((noreturn, cold, noinline)) void divided_by_zero(const char* name, V n, const char* at) {
  fault_at(at, "F002", "a divisor other than 0", "%s 0 %lld. Check for 0 first.", name, (long long)n);
}

static __attribute__((noreturn, cold, noinline)) void negative_exponent(V x, V n, const char* at) {
  fault_at(at, "F003", "an Int to a power of 0 or more", "%lld ^ %lld. Use Floats: toFloat n ^ -1.",
           (long long)x, (long long)n);
}

// MEMORY
// It is taken in a row and never given back piece by piece. A function with a work area of its own takes from there,
// and all of that is given back at once when its result has been copied out.

#define CHUNK (1 << 20)
#ifndef LARGE
#define LARGE ((size_t)1 << 25)
#endif
#ifndef AREA
#define AREA ((size_t)1 << 36)
#endif
static __thread V *next_free, *free_end, *kept_free, *kept_end, *work;
// Where the area ends that this thread works in, and how far its work area can be used.
static __thread V *area_end, *kept_area_end, *work_ready;
static __thread int working, is_spread;
static int is_limited;

// The memory of a program that carries out tasks moves between two steps, with all that is in its area. When several
// threads work within a step, each takes pieces of that area, so that what they make moves along.
#define PIECE ((size_t)1 << 14)
static V *shared, *shared_end;
static atomic_size_t shared_taken;

#include "areas.h"

static V* piece(size_t n) {
  size_t size = n > PIECE ? n : PIECE;
  V* made = shared + atomic_fetch_add(&shared_taken, size);
  if (made + size > shared_end) fault("out of memory");
  get_ready(made, made + size);
  if (size == n) return made;
  next_free = made + n;
  free_end = made + size;
  return made;
}

static void share_area(void) {
  shared = next_free;
  shared_end = area_end;
  atomic_store(&shared_taken, 0);
  next_free = free_end = 0;
}

static void end_sharing(void) {
  next_free = shared + atomic_load(&shared_taken);
  free_end = ready(next_free, shared_end);
  shared = 0;
}

static V* grow_in_area(size_t n) {
  size_t room = area_end - next_free;
  if (free_end == area_end || room < n) fault(working ? "the work area is full" : "out of memory");
  V *made = next_free, *until = room - n < STEP ? area_end : made + n + STEP;
  get_ready(made, until);
  free_end = until;
  if (working) work_ready = until;
  next_free = made + n;
  return made;
}

static __attribute__((noinline)) V* grow(size_t n) {
  if (!working && shared) return piece(n);
  if (working || is_limited) return grow_in_area(n);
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

// When an area is left, what is still needed is copied out of it. A value that is used in several places is copied
// once: the first word of the old one then has the address of the new one, and it has a mark, one bit for each word.
static __thread V* left;
static __thread uint64_t *marks, *marks_ready;
#define LEFT(v) ((uint64_t)((v) - (V)left) < AREA)

static void leaving(V* area, V* end) {
  if (!marks) {
    marks = reserve(AREA / 64);
    marks_ready = (uint64_t*)ready((V*)marks, (V*)marks + AREA / 512);
  }
  uint64_t* until = marks + (end - area) / 64 + 1;
  if (until > marks_ready) {
    get_ready((V*)marks, (V*)until);
    marks_ready = until;
  }
  left = area;
  memset(marks, 0, (until - marks) * 8);
}

static inline int moved(V v) {
  size_t word = P(v) - left;
  return marks[word / 64] >> word % 64 & 1;
}

static inline V move(V v, V* to) {
  size_t word = P(v) - left;
  marks[word / 64] |= (uint64_t)1 << word % 64;
  P(v)[0] = (V)to;
  return (V)to;
}

static V same(V a) { return a; }

static void enter(void) {
  if (!work) {
    work = reserve(AREA);
    work_ready = ready(work, work + AREA / 8);
  }
  kept_free = next_free;
  kept_end = free_end;
  kept_area_end = area_end;
  next_free = work;
  free_end = work_ready;
  area_end = work + AREA / 8;
  working = 1;
}

// How much of the area the last work took.
static __thread size_t worked;

static void leave(void) {
  leaving(work, next_free);
  worked = (next_free - work) * 8;
  next_free = kept_free;
  free_end = kept_end;
  area_end = kept_area_end;
  working = 0;
}

// After the copying. Each thread has an area, and one that once was large would keep its memory from all others.
static void give_back(void) {
  if (worked <= LARGE) return;
  give_memory_back(work, work + worked / 8);
  work_ready = ready(work, work + AREA / 8);
}

// NUMBERS

// What can go wrong is told with its place, which only the branch that is hardly ever taken needs. That branch works
// out the first number again from the result, because keeping it for the message made loops of sums slower.

static ALWAYS V add(V a, V b, const char* at) {
  V r;
  if (unlikely(__builtin_add_overflow(a, b, &r))) overflow((V)((uint64_t)r - (uint64_t)b), "+", b, at);
  return r;
}

static ALWAYS V sub(V a, V b, const char* at) {
  V r;
  if (unlikely(__builtin_sub_overflow(a, b, &r))) overflow((V)((uint64_t)r + (uint64_t)b), "-", b, at);
  return r;
}

static ALWAYS V negated(V a, const char* at) {
  if (unlikely(a == INT64_MIN))
    fault_at(at, "F001", INT_LIMITS, "-(%lld). Use smaller numbers, or a Float.", (long long)a);
  return -a;
}

static ALWAYS V mul(V a, V b, const char* at) {
  V r;
  if (unlikely(__builtin_mul_overflow(a, b, &r))) overflow(a, "*", b, at);
  return r;
}

static ALWAYS V idiv(V a, V b, const char* at) {
  if (b == 0) return 0;
  if (b != -1) return a / b;
  if (unlikely(a == INT64_MIN)) overflow(a, "//", b, at);
  return -a;
}

static ALWAYS V modby(V by, V n, const char* at) {
  if (unlikely(by == 0)) divided_by_zero("modBy", n, at);
  if (by == -1) return 0;
  V rest = n % by;
  return rest != 0 && (rest ^ by) < 0 ? rest + by : rest;
}

static ALWAYS V remainder_by(V by, V n, const char* at) {
  if (unlikely(by == 0)) divided_by_zero("remainderBy", n, at);
  return by == -1 ? 0 : n % by;
}

static V power(V x, V n, const char* at) {
  if (n < 0) negative_exponent(x, n, at);
  V made = 1, by = x, left = n;
  while (left) {
    if ((left & 1) && __builtin_mul_overflow(made, by, &made)) overflow(x, "^", n, at);
    left >>= 1;
    if (left && __builtin_mul_overflow(by, by, &by)) overflow(x, "^", n, at);
  }
  return made;
}

static inline double fl(V v) {
  double d;
  memcpy(&d, &v, 8);
  return d;
}

// As the cases of Order. What is no number is greater, on either side, as in JavaScript.
static inline V float_compare(V a, V b) { return fl(a) < fl(b) ? 0 : fl(a) == fl(b) ? 1 : 2; }

static inline V vf(double d) {
  V v;
  memcpy(&v, &d, 8);
  return v;
}

static V power_float(V x, V n) {
  return vf(fabs(fl(x)) == 1 && !isfinite(fl(n)) ? NAN : pow(fl(x), fl(n)));
}

// A half goes up, also below zero.
static inline double rounded(double d) {
  double below = floor(d);
  return d - below >= 0.5 ? below + 1 : below;
}

static __attribute__((noreturn, cold, noinline)) void not_an_int(const char* name, V number, const char* at);

static inline V whole(double d, const char* name, V number, const char* at) {
  if (unlikely(!(d >= -9223372036854775808.0 && d < 9223372036854775808.0))) not_an_int(name, number, at);
  return (V)d;
}

static inline V int_ceiling(V a, const char* at) { return whole(ceil(fl(a)), "ceiling", a, at); }
static inline V int_floor(V a, const char* at) { return whole(floor(fl(a)), "floor", a, at); }
static inline V int_round(V a, const char* at) { return whole(rounded(fl(a)), "round", a, at); }
static inline V int_truncate(V a, const char* at) { return whole(trunc(fl(a)), "truncate", a, at); }

// FUNCTION VALUES
// Code, how many arguments it still takes, how many it holds, and those. Only the code knows what they are, so it comes
// with what copies each of its arguments, or 0 for one that is all in its word.

typedef V (*Copier)(V);
typedef struct { V (*run)(V a); const Copier* held; } Code;

static inline __attribute__((always_inline)) V ap_some(V f, V n, V* a) {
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
    f = ((const Code*)c[0])->run((V)all);
    a += need;
    n -= need;
  }
  return f;
}

// Nearly all calls have one or two arguments, and are faster when that is known.
static __attribute__((noinline)) V ap_1(V f, V* a) { return ap_some(f, 1, a); }
static __attribute__((noinline)) V ap_2(V f, V* a) { return ap_some(f, 2, a); }
static __attribute__((noinline)) V ap_n(V f, V n, V* a) { return ap_some(f, n, a); }
static inline __attribute__((always_inline)) V ap(V f, V n, V* a) {
  return n == 1 ? ap_1(f, a) : n == 2 ? ap_2(f, a) : ap_n(f, n, a);
}

// A function that calls the one it is given first has a second form, with `_by` after its name. That one also takes the
// code and how many arguments it holds, when the compiler knows them. It becomes part of the C function that uses it,
// and there the call can disappear.
typedef V (*Run)(V a);
#define INSIDE static inline __attribute__((always_inline))

INSIDE V call_by(Run run, V held, V f, V n, V* a) {
  if (!run) return ap(f, n, a);
  V all[held + n];
  for (V i = 0; i < held; i++) all[i] = P(f)[3 + i];
  for (V i = 0; i < n; i++) all[held + i] = a[i];
  return run((V)all);
}

static V copy_function(V a) {
  if (!LEFT(a)) return a;
  if (moved(a)) return P(a)[0];
  V held = P(a)[2];
  V* p = al(3 + held);
  memcpy(p, P(a), (3 + held) * 8);
  const Copier* copies = ((const Code*)p[0])->held;
  for (V i = 0; i < held; i++)
    if (copies[i]) p[3 + i] = copies[i](p[3 + i]);
  return move(a, p);
}

// TEXTS

static const S empty_text = { 0 };

static S* text(V n) {
  S* s = (S*)al(1 + (n * 2 + 7) / 8);
  s->n = n;
  return s;
}

static V copy_text(V a) {
  if (!LEFT(a)) return a;
  if (moved(a)) return P(a)[0];
  V n = TX(a)->n;
  if (!n) return (V)&empty_text;
  S* s = text(n);
  memcpy(s->d, TX(a)->d, n * 2);
  return move(a, (V*)s);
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

// A letter's place among all of them. They are compared by their UTF-16 units, so pairs come before the last others.
static inline V in_order(V c) { return c >= 0xE000 && c <= 0xFFFF ? c + 0x110000 : c; }

static inline V put_char(uint16_t* d, V c) {
  if (c <= 0xFFFF) {
    d[0] = c;
    return 1;
  }
  d[0] = 0xD800 + ((c - 0x10000) >> 10);
  d[1] = 0xDC00 + ((c - 0x10000) & 0x3FF);
  return 2;
}

#include "letters.h"

static V char_from(V code) {
  return code < 0 || code > 0x10FFFF || (code >= 0xD800 && code < 0xE000) ? 0xFFFD : code;
}

static V shifted(const Shift* all, V count, V c) {
  V low = 0;
  while (low < count) {
    V middle = (low + count) / 2;
    if (all[middle].last < c) low = middle + 1;
    else count = middle;
  }
  const Shift* found = all + low;
  return found->first <= c && (c - found->first) % found->step == 0 ? c + found->by : c;
}

static V in_ranges(const int32_t (*all)[2], V count, V c) {
  V low = 0, end = count;
  while (low < end) {
    V middle = (low + end) / 2;
    if (all[middle][1] < c) low = middle + 1;
    else end = middle;
  }
  return low < count && all[low][0] <= c;
}

#define COUNT(all) ((V)(sizeof(all) / sizeof(*(all))))

static V to_capital(V c) {
  if (c < 128) return c >= 'a' && c <= 'z' ? c - 32 : c;
  if (c == 0x131) return 'I';
  return c > capitals[COUNT(capitals) - 1].last ? c : shifted(capitals, COUNT(capitals), c);
}

static V to_small(V c) {
  if (c < 128) return c >= 'A' && c <= 'Z' ? c + 32 : c;
  if (c == 0x130) return 'i';
  return c > smalls[COUNT(smalls) - 1].last ? c : shifted(smalls, COUNT(smalls), c);
}

static V is_pair(const S* s, V i) {
  return i >= 0 && i + 1 < s->n && (s->d[i] & 0xFC00) == 0xD800 && (s->d[i + 1] & 0xFC00) == 0xDC00;
}

// Whether a capital sigma is the last letter of a word, where its small letter is another one.
static V ends_word(const S* s, V i) {
  V before = i, after = i + 1, taken;
  do before -= is_pair(s, before - 2) ? 2 : 1;
  while (before >= 0 && in_ranges(ignored, COUNT(ignored), char_at(s, before, &taken)));
  if (before < 0 || !in_ranges(cased, COUNT(cased), char_at(s, before, &taken))) return 0;
  while (after < s->n && in_ranges(ignored, COUNT(ignored), char_at(s, after, &taken))) after += taken;
  return after >= s->n || !in_ranges(cased, COUNT(cased), char_at(s, after, &taken));
}

static const uint16_t* longer_of(V c) {
  if (c < 0xDF || c > 0xFFFF) return 0;
  for (V i = 0; i < COUNT(longer); i++)
    if (longer[i][0] == c) return longer[i] + 1;
  return 0;
}

// Gives how long the text is with the other letters, and writes it unless `to` is 0.
static V with_letters(const S* s, V is_upper, uint16_t* to) {
  V count = 0;
  uint16_t pair[2];
  for (V i = 0, taken; i < s->n; i += taken) {
    V c = char_at(s, i, &taken);
    const uint16_t* several = is_upper ? longer_of(c) : 0;
    if (several) {
      for (V at = 0; at < 3 && several[at]; at++, count++)
        if (to) to[count] = several[at];
      continue;
    }
    // Half of a pair stays what it is.
    if (taken == 1 && (s->d[i] & 0xF800) == 0xD800) {
      if (to) to[count] = s->d[i];
      count++;
      continue;
    }
    if (!is_upper && c == 0x130) {
      if (to) to[count] = 'i', to[count + 1] = 0x307;
      count += 2;
      continue;
    }
    c = is_upper ? to_capital(c) : c == 0x3A3 && ends_word(s, i) ? 0x3C2 : to_small(c);
    count += put_char(to ? to + count : pair, c);
  }
  return count;
}

static V text_with_letters(V t, V is_upper) {
  V count = with_letters(TX(t), is_upper, 0);
  if (!count) return (V)&empty_text;
  S* s = text(count);
  with_letters(TX(t), is_upper, s->d);
  return (V)s;
}

static V text_upper(V t) { return text_with_letters(t, 1); }
static V text_lower(V t) { return text_with_letters(t, 0); }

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

INSIDE V text_foldl_by(Run run, V held, V f, V state, V t) {
  V taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V given[2] = { char_at(TX(t), i, &taken), state };
    state = call_by(run, held, f, 2, given);
  }
  return state;
}

static V text_foldl(V f, V state, V t) { return text_foldl_by(0, 0, f, state, t); }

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

static V text_ascii(const char* from) {
  V n = strlen(from);
  S* s = text(n);
  for (V i = 0; i < n; i++) s->d[i] = from[i];
  return (V)s;
}

// The fewest digits that give the number back, written as JavaScript writes them.
static V text_float(V v) {
  double number = fl(v);
  if (isnan(number)) return text_ascii("NaN");
  if (isinf(number)) return text_ascii(number > 0 ? "Infinity" : "-Infinity");
  if (number == 0) return text_ascii("0");
  char found[40], made[64], *to = made;
  int count = 1;
  do snprintf(found, 40, "%.*e", count - 1, fabs(number));
  while (strtod(found, 0) != fabs(number) && count++ < 17);
  // As d.ddde+x: the digits without the point, and where the point belongs.
  int point = atoi(strchr(found, 'e') + 1) + 1;
  char digits[20] = { found[0] };
  memcpy(digits + 1, found + 2, count - 1);
  if (number < 0) *to++ = '-';
  if (point > 0 && point <= 21) {
    for (int i = 0; i < point || i < count; i++) {
      if (i == point) *to++ = '.';
      *to++ = i < count ? digits[i] : '0';
    }
    *to = 0;
  } else if (point > -6 && point <= 0) sprintf(to, "0.%.*s%s", -point, "000000", digits);
  else sprintf(to, "%c%s%se%+d", digits[0], count > 1 ? "." : "", digits + 1, point - 1);
  return text_ascii(made);
}

static V text_to_float(V t) {
  V n = TX(t)->n, start = n && (TX(t)->d[0] == '+' || TX(t)->d[0] == '-');
  char* read = malloc(n + 1);
  if (!read) fault("out of memory");
  // Digits with a point somewhere, and an exponent with digits.
  V at = start, digits = 0, is_number = 1;
  for (V i = 0; i < n; i++) read[i] = TX(t)->d[i] < 128 ? TX(t)->d[i] : '?';
  read[n] = 0;
  for (; at < n && read[at] >= '0' && read[at] <= '9'; at++) digits++;
  if (read[at] == '.')
    for (at++; at < n && read[at] >= '0' && read[at] <= '9'; at++) digits++;
  if (digits && (read[at] == 'e' || read[at] == 'E')) {
    at++;
    if (read[at] == '+' || read[at] == '-') at++;
    is_number = read[at] >= '0' && read[at] <= '9';
    while (read[at] >= '0' && read[at] <= '9') at++;
  }
  is_number = (is_number && digits && at == n) || strcmp(read + start, "Infinity") == 0;
  V number = vf(is_number ? strtod(read, 0) : 0);
  free(read);
  if (!is_number) return 1;
  V* p = al(2);
  p[0] = 0;
  p[1] = number;
  return (V)p;
}

static V text_reverse(V t) {
  V n = TX(t)->n;
  S* s = text(n);
  for (V i = 0; i < n; i++) {
    uint16_t unit = TX(t)->d[i];
    // Both halves of a pair stay in their order.
    if (unit >= 0xD800 && unit < 0xDC00 && i + 1 < n && TX(t)->d[i + 1] >> 10 == 0x37) {
      s->d[n - i - 2] = unit;
      s->d[n - i - 1] = TX(t)->d[i + 1];
      i++;
    } else s->d[n - i - 1] = unit;
  }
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

INSIDE V fold_by(Run run, V held, V f, V state, V l) {
  for (; l; l = P(l)[1]) {
    V given[2] = { P(l)[0], state };
    state = call_by(run, held, f, 2, given);
  }
  return state;
}

static V fold(V f, V state, V l) { return fold_by(0, 0, f, state, l); }

INSIDE V fold_range_by(Run run, V held, V f, V state, V low, V high) {
  for (V n = low; n <= high; n++) {
    V given[2] = { n, state };
    state = call_by(run, held, f, 2, given);
    if (n == INT64_MAX) break;
  }
  return state;
}

static V fold_range(V f, V state, V low, V high) { return fold_range_by(0, 0, f, state, low, high); }

#define fold_reversed_by(run, held, f, state, l) fold_by(run, held, f, state, reverse(l))
#define fold_reversed(f, state, l) fold(f, state, reverse(l))

#include "deep.h"
#include "spread.h"

// How many words the first items of a list may take before the others are given to all cores. This is about a tenth
// of a millisecond, and to wake the threads takes less.
#ifndef MUCH
#define MUCH ((size_t)1 << 14)
#endif

// These make a list from its start: `last` is where the address of the next part goes.
INSIDE V list_map_by(Run run, V held, V f, V l, Copier copies) {
  V first = 0, *last = &first, *before = next_free;
  for (; l; l = P(l)[1]) {
    V given[1] = { P(l)[0] };
    V* p = P(cons(call_by(run, held, f, 1, given), 0));
    *last = (V)p;
    last = p + 1;
    if (unlikely((size_t)(next_free - before) > MUCH)) {
      *last = spread(f, P(l)[1], copies);
      break;
    }
  }
  return first;
}

static V list_map(V f, V l, Copier copies) { return list_map_by(0, 0, f, l, copies); }

INSIDE V list_filter_by(Run run, V held, V f, V l) {
  V first = 0, *last = &first;
  for (; l; l = P(l)[1]) {
    V given[1] = { P(l)[0] };
    if (!call_by(run, held, f, 1, given)) continue;
    V* p = P(cons(P(l)[0], 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V list_filter(V f, V l) { return list_filter_by(0, 0, f, l); }

static V list_append(V a, V b) {
  V first = b, *last = &first;
  for (; a; a = P(a)[1]) {
    V* p = P(cons(P(a)[0], b));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

INSIDE V map2_by(Run run, V held, V f, V a, V b) {
  V first = 0, *last = &first;
  for (; a && b; a = P(a)[1], b = P(b)[1]) {
    V given[2] = { P(a)[0], P(b)[0] };
    V* p = P(cons(call_by(run, held, f, 2, given), 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V map2(V f, V a, V b) { return map2_by(0, 0, f, a, b); }

static V map_many(V f, V count, V* lists) {
  V first = 0, *last = &first;
  for (;;) {
    V given[count];
    for (V i = 0; i < count; i++) {
      if (!lists[i]) return first;
      given[i] = P(lists[i])[0];
      lists[i] = P(lists[i])[1];
    }
    V* p = P(cons(ap(f, count, given), 0));
    *last = (V)p;
    last = p + 1;
  }
}

// Items that are equal stay in their order. Either `key` gives what `order` compares, or `compare` compares items.
static V sorted(V key, V compare, V l, V (*order)(V, V)) {
  size_t n = list_length(l), at = 0;
  if (n < 2) return l;
  V(*rows)[2] = malloc(n * 32);
  if (!rows) fault("out of memory");
  V(*from)[2] = rows, (*to)[2] = rows + n;
  for (V r = l; r; r = P(r)[1], at++) {
    V given[1] = { P(r)[0] };
    from[at][0] = key ? ap(key, 1, given) : 0;
    from[at][1] = P(r)[0];
  }
  for (size_t width = 1; width < n; width *= 2) {
    for (size_t start = 0; start < n; start += 2 * width) {
      size_t middle = start + width < n ? start + width : n;
      size_t end = middle + width < n ? middle + width : n;
      size_t left = start, right = middle;
      for (size_t k = start; k < end; k++) {
        int takes_left = left < middle;
        if (takes_left && right < end) {
          V items[2] = { from[left][1], from[right][1] };
          takes_left = (key ? order(from[left][0], from[right][0]) : ap(compare, 2, items)) < 2;
        }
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

static V sort_by(V key, V l, V (*order)(V, V)) { return sorted(key, 0, l, order); }
static V sort_with(V compare, V l) { return sorted(0, compare, l, 0); }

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

static V* row(V n) {
  V* made = al(1 + n);
  made[0] = n;
  return made;
}

static V row_of_one(V a) {
  V* made = row(1);
  made[1] = a;
  return (V)made;
}

static V row_made(V n, V from, V f) {
  V* made = row(n);
  for (V i = 0; i < n; i++) {
    V given[1] = { from + i };
    made[1 + i] = ap(f, 1, given);
  }
  return (V)made;
}

static V row_set(V i, V a, V old) {
  V n = P(old)[0];
  if ((uint64_t)i >= (uint64_t)n) fault("no such item");
  V* made = row(n);
  memcpy(made + 1, P(old) + 1, n * 8);
  made[1 + i] = a;
  return (V)made;
}

static V row_push(V a, V old) {
  V n = P(old)[0];
  V* made = row(n + 1);
  memcpy(made + 1, P(old) + 1, n * 8);
  made[1 + n] = a;
  return (V)made;
}

INSIDE V row_foldl_by(Run run, V held, V f, V state, V items) {
  for (V i = 1; i <= P(items)[0]; i++) {
    V given[2] = { P(items)[i], state };
    state = call_by(run, held, f, 2, given);
  }
  return state;
}

static V row_foldl(V f, V state, V items) { return row_foldl_by(0, 0, f, state, items); }

INSIDE V row_foldr_by(Run run, V held, V f, V state, V items) {
  for (V i = P(items)[0]; i > 0; i--) {
    V given[2] = { P(items)[i], state };
    state = call_by(run, held, f, 2, given);
  }
  return state;
}

static V row_foldr(V f, V state, V items) { return row_foldr_by(0, 0, f, state, items); }

INSIDE V row_map_by(Run run, V held, V f, V items) {
  V n = P(items)[0], *made = row(n);
  for (V i = 1; i <= n; i++) {
    V given[1] = { P(items)[i] };
    made[i] = call_by(run, held, f, 1, given);
  }
  return (V)made;
}

static V row_map(V f, V items) { return row_map_by(0, 0, f, items); }

INSIDE V row_indexed_map_by(Run run, V held, V f, V from, V items) {
  V n = P(items)[0], *made = row(n);
  for (V i = 1; i <= n; i++) {
    V given[2] = { from + i - 1, P(items)[i] };
    made[i] = call_by(run, held, f, 2, given);
  }
  return (V)made;
}

static V row_indexed_map(V f, V from, V items) { return row_indexed_map_by(0, 0, f, from, items); }

// A place below 0 counts back from the end.
static V row_slice(V from, V to, V items) {
  V n = P(items)[0];
  if (from < 0) from += n;
  if (to < 0) to += n;
  from = from < 0 ? 0 : from;
  to = to > n ? n : to;
  if (from >= to) return (V)&no_items;
  V* made = row(to - from);
  memcpy(made + 1, P(items) + 1 + from, (to - from) * 8);
  return (V)made;
}

// Adds items until there are `most`.
static V row_append(V most, V first, V second) {
  V n = P(first)[0], more = most - n;
  if (more < 0) more = 0;
  if (more > P(second)[0]) more = P(second)[0];
  V* made = row(n + more);
  memcpy(made + 1, P(first) + 1, n * 8);
  memcpy(made + 1 + n, P(second) + 1, more * 8);
  return (V)made;
}

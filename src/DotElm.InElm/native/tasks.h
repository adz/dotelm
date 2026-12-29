// Work that a program describes and `carry_out` does. A task says what it is, and has what it needs:
//   DONE, FAILED     a value, and what copies it
//   THEN, INSTEAD    the function for the result or the error of another task, and that task
//   ASKED            what does it, what copies each thing it is given or 0, how many there are, and those
//   CLEANUP          what releases a resource, the opaque handle, and the task that owns it
#include <errno.h>
#include <time.h>

enum { DONE, FAILED, THEN, INSTEAD, ASKED, CLEANUP };
typedef V (*Work)(V*);
typedef void (*Release)(V);

static V three_words(V a, V b, V c) {
  V* p = al(3);
  p[0] = a;
  p[1] = b;
  p[2] = c;
  return (V)p;
}

static V succeed(V value, Copier copies) { return three_words(DONE, value, (V)copies); }
static V fail(V error, Copier copies) { return three_words(FAILED, error, (V)copies); }
static V next(V when, V function, V first) { return three_words(when, function, first); }

static V cleanup(Release release, V handle, V first) {
  V* p = al(4);
  p[0] = CLEANUP;
  p[1] = (V)release;
  p[2] = handle;
  p[3] = first;
  return (V)p;
}

static V asked_with(Work work, const Copier* copies, V count, V* given) {
  V* p = al(4 + count);
  p[0] = ASKED;
  p[1] = (V)work;
  p[2] = (V)copies;
  p[3] = count;
  memcpy(p + 4, given, count * 8);
  return (V)p;
}

static const Copier texts[] = { copy_text, copy_text };

static V asked(Work work, V count, V first, V second) {
  V given[2] = { first, second };
  return asked_with(work, texts, count, given);
}

// Follows a row of tasks instead of calling itself for each, so that the row can have any length.
static V copy_task(V a) {
  V first = 0, *last = &first;
  for (;;) {
    if (!LEFT(a) || moved(a)) {
      *last = LEFT(a) ? P(a)[0] : a;
      return first;
    }
    V *t = P(a), kind = t[0], size = kind == ASKED ? 4 + t[3] : kind == CLEANUP ? 4 : 3;
    V* p = al(size);
    memcpy(p, t, size * 8);
    if (kind <= FAILED) p[1] = ((Copier)t[2])(t[1]);
    else if (kind == ASKED) {
      const Copier* copies = (const Copier*)t[2];
      if (copies)
        for (V index = 4; index < size; index++)
          if (copies[index - 4]) p[index] = copies[index - 4](t[index]);
    } else if (kind != CLEANUP) p[1] = copy_function(t[1]);
    *last = move(a, p);
    if (kind != THEN && kind != INSTEAD && kind != CLEANUP) return first;
    last = p + (kind == CLEANUP ? 3 : 2);
    a = *last;
  }
}

// A program works in one of two areas. Between two steps nothing is needed but the task and what waits for its result,
// so when an area has twice what was needed the last time, that is copied to the other one.
#ifndef FEW
#define FEW ((V)1 << 15)
#endif
static V *areas[2], enough = FEW;
static int current;

static void use_area(void) {
  next_free = areas[current];
  area_end = next_free + AREA / 8;
  free_end = ready(next_free, area_end);
}

static void begin(void) {
  areas[0] = reserve(AREA);
  areas[1] = reserve(AREA);
  use_area();
  is_limited = 1;
}

// From here on values are made in the other area. Gives the end of the old one, for `left_behind`.
static V* change_area(void) {
  V *old = areas[current], *end = next_free;
  current = !current;
  use_area();
  leaving(old, end);
  return end;
}

// After the copying: nothing uses the old area any more.
static void left_behind(V* end) {
  V *old = areas[!current], needed = next_free - areas[current];
  enough = needed * 2 > FEW ? needed * 2 : FEW;
#ifdef SPOIL
  // For tests: whatever was forgotten to copy is then wrong at once.
  memset(old, 0x7B, (end - old) * 8);
#endif
  if (end - old > 1 << 21) give_memory_back(old, end);
}

static void tidy(V* task, V* waiting) {
  V* end = change_area();
  *task = copy_task(*task);
  *waiting = copy_task(*waiting);
  left_behind(end);
}

// Gives a task that is done or has failed. `waiting` has the same form as a task: the function for the next result, and
// what waits after it.
static V carry_out(V task) {
  V waiting = 0;
  for (;;) {
    V* t = P(task);
    if (t[0] == ASKED) task = ((Work)t[1])(t + 4);
    else if (t[0] == THEN || t[0] == INSTEAD) {
      waiting = three_words(t[0], t[1], waiting);
      task = t[2];
    } else if (t[0] == CLEANUP) {
      waiting = cleanup((Release)t[1], t[2], waiting);
      task = t[3];
    } else {
      V wanted = t[0] == DONE ? THEN : INSTEAD;
      while (waiting && P(waiting)[0] != wanted) {
        V* skipped = P(waiting);
        if (skipped[0] == CLEANUP) {
          ((Release)skipped[1])(skipped[2]);
          waiting = skipped[3];
        } else waiting = skipped[2];
      }
      if (!waiting) return task;
      V given[1] = { t[1] }, function = P(waiting)[1];
      waiting = P(waiting)[2];
      task = ap(function, 1, given);
    }
    if (unlikely(next_free - areas[current] > enough)) tidy(&task, &waiting);
  }
}

// CLOCK AND WAITING

// The milliseconds since some moment, which setting the clock does not change.
static V passed_ms(void) {
#ifdef _WIN32
  return GetTickCount64();
#else
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (V)t.tv_sec * 1000 + t.tv_nsec / 1000000;
#endif
}

static void wait_milliseconds(double left) {
  while (left > 0 && isfinite(left)) {
    double part = fmin(left, 86400000);
#ifdef _WIN32
    Sleep((DWORD)ceil(part));
#else
    struct timespec delay;
    int64_t nanos = (int64_t)ceil(part * 1000000);
    delay.tv_sec = nanos / 1000000000;
    delay.tv_nsec = nanos % 1000000000;
    while (nanosleep(&delay, &delay) && errno == EINTR) {}
#endif
    left -= part;
  }
}

static V sleep_now(V* given) {
  wait_milliseconds(fl(given[0]));
  return succeed(0, same);
}

static V sleep_task(V milliseconds) {
  return asked_with(sleep_now, 0, 1, &milliseconds);
}

static V clock_now(V* given) {
#ifdef _WIN32
  FILETIME found;
  GetSystemTimeAsFileTime(&found);
  uint64_t ticks = ((uint64_t)found.dwHighDateTime << 32) | found.dwLowDateTime;
  V milliseconds = (V)(ticks / 10000) - 11644473600000LL;
#else
  struct timespec found;
  if (clock_gettime(CLOCK_REALTIME, &found)) fault("reading the clock failed");
  V milliseconds = (V)found.tv_sec * 1000 + found.tv_nsec / 1000000;
#endif
  return succeed(ap(given[0], 1, &milliseconds), (Copier)given[1]);
}

static V zone_now(V* given) {
#ifdef _WIN32
  TIME_ZONE_INFORMATION found;
  DWORD season = GetTimeZoneInformation(&found);
  if (season == TIME_ZONE_ID_INVALID) fault("reading the local zone failed");
  V offset = -found.Bias;
  if (season == TIME_ZONE_ID_STANDARD) offset -= found.StandardBias;
  if (season == TIME_ZONE_ID_DAYLIGHT) offset -= found.DaylightBias;
#else
  time_t now = time(0);
  struct tm found;
  if (!localtime_r(&now, &found)) fault("reading the local zone failed");
  V offset = found.tm_gmtoff / 60;
#endif
  V args[] = { offset, 0 };
  return succeed(ap(given[0], 2, args), (Copier)given[1]);
}

static const Copier clock_args[] = { copy_function, 0 };

static V clock_task(V convert, Copier result) {
  V args[] = { convert, (V)result };
  return asked_with(clock_now, clock_args, 2, args);
}

static V zone_task(V convert, V unit, Copier result) {
  V args[] = { convert, (V)result };
  return asked_with(zone_now, clock_args, 2, args);
}

// RESULTS

// Something else may hold the same list, or its end, and have moved it before.
static V copy_list(V a, Copier copy_item) {
  V first = 0, *last = &first;
  while (a && LEFT(a) && !moved(a)) {
    V item = copy_item(P(a)[0]), rest = P(a)[1];
    V* p = P(cons(item, 0));
    *last = move(a, p);
    last = p + 1;
    a = rest;
  }
  *last = a && LEFT(a) ? P(a)[0] : a;
  return first;
}

static V copy_words(V a) { return copy_list(a, same); }
static V copy_texts(V a) { return copy_list(a, copy_text); }

#define NOTHING ((V)1)

static V just(V value) {
  V* p = al(2);
  p[0] = 0;
  p[1] = value;
  return (V)p;
}

static V copy_maybe_text(V a) { return a == NOTHING ? a : just(copy_text(P(a)[1])); }

// UTF-8
// `strictly` refuses what is no UTF-8 and gives 0. Otherwise that becomes the replacement character.

static V text_of_bytes(const unsigned char* from, size_t size, int strictly) {
  S* s = text(size);
  V at = 0;
  for (size_t i = 0; i < size;) {
    V c = from[i++];
    if (c >= 0x80) {
      int more = c >= 0xC2 && c < 0xE0 ? 1 : (c & 0xF0) == 0xE0 ? 2 : c >= 0xF0 && c < 0xF5 ? 3 : 0;
      int low = c == 0xE0 ? 0xA0 : c == 0xF0 ? 0x90 : 0x80, high = c == 0xED ? 0x9F : c == 0xF4 ? 0x8F : 0xBF;
      c = more ? c & 0x3F >> more : 0xFFFD;
      if (!more && strictly) return 0;
      for (; more; more--) {
        if (i >= size || from[i] < low || from[i] > high) {
          if (strictly) return 0;
          c = 0xFFFD;
          break;
        }
        c = c << 6 | (from[i++] & 0x3F);
        low = 0x80;
        high = 0xBF;
      }
    }
    at += put_char(s->d + at, c);
  }
  s->n = at;
  return (V)s;
}

static V text_of_c(const char* from) { return text_of_bytes((const unsigned char*)from, strlen(from), 0); }

#ifdef _WIN32
static V text_of_wide(const wchar_t* from) {
  size_t size = wcslen(from);
  S* value = text(size);
  memcpy(value->d, from, size * sizeof *from);
  return (V)value;
}
#endif

// Gives memory that the caller frees, with a 0 after the end. Half of a pair is refused, or replaced.
static unsigned char* bytes_of_text(V t, size_t* size, int strictly) {
  unsigned char *made = malloc(TX(t)->n * 3 + 1), *to = made;
  if (!made) fault("out of memory");
  V taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V c = char_at(TX(t), i, &taken);
    if (strictly && c == 0xFFFD && TX(t)->d[i] != 0xFFFD) {
      free(made);
      return 0;
    }
    if (c < 0x80) *to++ = c;
    else {
      if (c < 0x800) *to++ = 0xC0 | c >> 6;
      else {
        if (c < 0x10000) *to++ = 0xE0 | c >> 12;
        else {
          *to++ = 0xF0 | c >> 18;
          *to++ = 0x80 | (c >> 12 & 0x3F);
        }
        *to++ = 0x80 | (c >> 6 & 0x3F);
      }
      *to++ = 0x80 | (c & 0x3F);
    }
  }
  *to = 0;
  *size = to - made;
  return made;
}

// FAILURES
// A pair of texts: the name of a case of the type that Elm makes of it, and the reason.

static V copy_failure(V pair) {
  if (!LEFT(pair)) return pair;
  if (moved(pair)) return P(pair)[0];
  V* copy = al(2);
  copy[0] = copy_text(P(pair)[0]);
  copy[1] = copy_text(P(pair)[1]);
  return move(pair, copy);
}

static V failure(const char* kind, V reason) {
  V* pair = al(2);
  pair[0] = text_of_c(kind);
  pair[1] = reason;
  return fail((V)pair, copy_failure);
}

#include "lexing.h"
#include <time.h>
#include <sys/resource.h>
static double now(void) { struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); return t.tv_sec * 1e3 + t.tv_nsec / 1e6; }
static void w(V v) { fwrite(&v, 8, 1, stdout); }
static void units(V s) { w(TX(s)->n); fwrite(TX(s)->d, 2, TX(s)->n, stdout); }
static void show(V r) {
  for (V l = P(r)[0]; l; l = P(l)[1]) {
    V* t = P(P(l)[0]); V k = t[1];
    if (BOX(k)) { V* p = P(P(k)[1]); static const S bar = { 1, { '|' } }; w(P(k)[0]); units(append(p[0], append((V)&bar, append(p[1], append((V)&bar, p[2]))))); }
    else { w(k); units((V)&empty_text); }
    units(t[2]); for (int i = 3; i < 9; i++) w(t[i]);
  }
  w(-1);
  for (V l = P(r)[1]; l; l = P(l)[1]) { V* t = P(P(l)[0]); w(t[1]); units(t[2]); for (int i = 3; i < 9; i++) w(t[i]); }
  w(-1);
}
typedef struct { V *hp, *he; V** chunks; size_t nchunks, cap, cur; } Area;
static Area take(void) { return (Area){ hp, he, chunks, nchunks, cap, cur }; }
static void put(Area a) { hp = a.hp; he = a.he; chunks = a.chunks; nchunks = a.nchunks; cap = a.cap; cur = a.cur; }
int main(int c, char** a) {
  start();
  FILE* f = fopen(a[2], "rb"); fseek(f, 0, SEEK_END); size_t n = ftell(f); rewind(f); char* all = malloc(n + 8); if (fread(all, 1, n, f) != n) return 2;
  size_t count = 0, room = 0; S** texts = 0;
  for (size_t at = 0; at < n; count++) {
    V len; memcpy(&len, all + at, 8); if (count == room) texts = realloc(texts, (room = room ? room * 2 : 256) * 8);
    texts[count] = malloc(8 + len * 2); memcpy(texts[count], all + at, 8 + len * 2); at += 8 + len * 2;
  }
  free(all);
  Mark m = mark();
  if (a[1][0] == 's') { for (size_t i = 0; i < count; i++) { drop(m); show(SCAN((V)texts[i])); } return 0; }
  if (a[1][0] == 'k') { // Everything found is kept: made in one area, copied to the other, and the first emptied.
    int rounds = atoi(a[3]); double worst = 0, copying = 0, total = 0; V* kept = malloc(count * 8);
    Area working = take(), keeping = { 0 }; size_t bytes = 0;
    for (int r = 0; r < rounds; r++) {
      keeping.cur = 0; keeping.hp = keeping.he = 0;
      double s = now();
      for (size_t i = 0; i < count; i++) {
        put(working); drop(m); V made = SCAN((V)texts[i]); working = take();
        double x = now(); put(keeping); kept[i] = KEEP_SCAN(made); keeping = take(); double y = now() - x;
        copying += y; if (y > worst) worst = y;
      }
      total += now() - s;
    }
    bytes = keeping.cur * CHUNK * 8;
    printf("keeping everything: %.1f ms a round, of which copying %.1f; longest copy %.2f ms; kept %.0f MB\n", total / rounds, copying / rounds, worst, bytes / 1e6);
    if (c > 4) for (size_t i = 0; i < count; i++) show(kept[i]);
    return 0;
  }
  int rounds = atoi(a[3]); double best = 1e9, first = 0, worst = 0, sum = 0;
  for (int r = 0; r < rounds; r++) { double s = now(); for (size_t i = 0; i < count; i++) { drop(m); SCAN((V)texts[i]); } double e = now() - s; if (!r) first = e; if (e < best) best = e; if (e > worst) worst = e; sum += e; }
  struct rusage u; getrusage(RUSAGE_SELF, &u);
  printf("mean %.1f ms, first %.1f, best %.1f, worst %.1f; working memory taken %.0f MB; whole process %.0f MB\n", sum / rounds, first, best, worst, mapped / 1e6, u.ru_maxrss / 1e3);
}

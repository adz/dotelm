// SEVERAL CORES
// `List.map` of a function that turns out to be much work gives the items that are left to all cores, one thread each. An
// Elm function changes nothing that others can see, so nobody can tell. Each item works in the work area of its thread,
// which is empty again after it.

#include "cores.h"

#define NOWHERE INT64_MAX
typedef struct {
  V function, count, grain, *items, *results;
  Copier copies;
  _Atomic V next;
} Job;

static Job job;
static long job_number;
static int busy;
static pthread_mutex_t job_lock = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t job_is_there = PTHREAD_COND_INITIALIZER, job_is_done = PTHREAD_COND_INITIALIZER;

static void take_part(int thread) {
  is_spread = 1;
  for (;;) {
    // As long as it is not known which items these will be, they may come before those of any other thread.
    atomic_store(&places[thread], 0);
    V from = atomic_fetch_add(&job.next, job.grain), to = from + job.grain;
    if (to > job.count) to = job.count;
    for (V i = from; i < to; i++) {
      atomic_store(&places[thread], i);
      place = i;
      V given[1] = { job.items[i] };
      enter();
      V made = ap(job.function, 1, given);
      leave();
      job.results[i] = job.copies(made);
      give_back();
    }
    if (to == job.count) break;
  }
  place = -1;
  atomic_store(&places[thread], NOWHERE);
  is_spread = 0;
}

static void* help(void* thread) {
  long seen = 0;
  watch_stack();
  pthread_mutex_lock(&job_lock);
  for (;;) {
    while (job_number == seen) pthread_cond_wait(&job_is_there, &job_lock);
    seen = job_number;
    busy++;
    pthread_mutex_unlock(&job_lock);
    // What is left of the last piece may be in an area that is not used any more.
    if (shared) next_free = free_end = 0;
    take_part((intptr_t)thread);
    pthread_mutex_lock(&job_lock);
    if (!--busy) pthread_cond_signal(&job_is_done);
  }
}

// A function that calls itself goes as deep as what it is given, such as a list or an expression. The memory for it is only
// taken when it is used.
#define STACK ((size_t)1 << 30)

#ifdef _WIN32
typedef HANDLE Thread;

// `pthread_create` takes all the memory for the stack at once there.
static int start_thread(Thread* made, void* (*work)(void*), void* given) {
  *made = CreateThread(0, STACK, (LPTHREAD_START_ROUTINE)(void*)work, given, STACK_SIZE_PARAM_IS_A_RESERVATION, 0);
  return *made != 0;
}

static void wait_for_end(Thread made) { WaitForSingleObject(made, INFINITE); }
static void let_go(Thread made) { CloseHandle(made); }
#else
typedef pthread_t Thread;

static int start_thread(Thread* made, void* (*work)(void*), void* given) {
  pthread_attr_t with;
  pthread_attr_init(&with);
  pthread_attr_setstacksize(&with, STACK);
  return !pthread_create(made, &with, work, given);
}

static void wait_for_end(Thread made) { pthread_join(made, 0); }
static void let_go(Thread made) { pthread_detach(made); }
#endif

typedef struct { int (*program)(int, char**); int count; char** given; int code; } Beginning;

static void* on_deep_stack(void* given) {
  Beginning* it = given;
  watch_stack();
  it->code = it->program(it->count, it->given);
  return 0;
}

// Runs the whole program on a thread with that much stack, whatever the shell gives a program.
static int deeply(int (*program)(int, char**), int count, char** given) {
  Beginning it = { program, count, given, 0 };
  Thread made;
  if (!start_thread(&made, on_deep_stack, &it)) return program(count, given);
  wait_for_end(made);
  return it.code;
}

// How many the user of the compiler asked for, or 0 for one on each core.
static size_t asked_threads;

// One that can't be made is done without.
static void start_threads(void) {
  size_t wanted = asked_threads ? asked_threads : (size_t)cores();
  if (wanted > MOST_THREADS) wanted = MOST_THREADS;
  for (int i = 0; i < MOST_THREADS; i++) places[i] = NOWHERE;
  for (threads = 1; threads < (int)wanted; threads++) {
    Thread made;
    if (!start_thread(&made, help, (void*)(intptr_t)threads)) break;
    let_go(made);
  }
}

// Gives the results for the rest of a list. In a work area already, it is done by this thread alone.
static __attribute__((noinline)) V spread(V function, V l, Copier copies) {
  V first = 0, *last = &first;
  V count = working || is_spread ? 0 : list_length(l);
  if (count < 2) {
    for (; l; l = P(l)[1]) {
      V given[1] = { P(l)[0] };
      V* p = P(cons(ap(function, 1, given), 0));
      *last = (V)p;
      last = p + 1;
    }
    return first;
  }
  if (!threads) start_threads();
  V* rows = malloc(count * 16);
  if (!rows) fault("out of memory");
  for (V i = 0; l; l = P(l)[1]) rows[i++] = P(l)[0];
  pthread_mutex_lock(&job_lock);
  // One that came too late for the last job may still find out that there is nothing left.
  while (busy) pthread_cond_wait(&job_is_done, &job_lock);
  job.function = function;
  job.count = count;
  job.grain = count / (threads * 8) + 1;
  job.items = rows;
  job.results = rows + count;
  job.copies = copies;
  job.next = 0;
  if (is_limited) share_area();
  job_number++;
  pthread_cond_broadcast(&job_is_there);
  pthread_mutex_unlock(&job_lock);
  take_part(0);
  pthread_mutex_lock(&job_lock);
  while (busy) pthread_cond_wait(&job_is_done, &job_lock);
  if (shared) end_sharing();
  pthread_mutex_unlock(&job_lock);
  for (V i = 0; i < count; i++) {
    V* p = P(cons(rows[count + i], 0));
    *last = (V)p;
    last = p + 1;
  }
  free(rows);
  return first;
}

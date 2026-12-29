// What ChildProcess.Raw asks of the system. The rule for finding a program is the one in packages/child-process.

// What came through one pipe.
typedef struct {
  unsigned char* bytes;
  V size, room, total;
  V kept, most; // The limits, or -1.
} Said;

typedef struct { V program_time, whole_time; Said output, errors; } ChildRun;

// Gives 0 when that is more than may come.
static int take(Said* said, const unsigned char* from, V count) {
  if (said->most >= 0 && count > said->most - said->total) return 0;
  said->total += count;
  if (said->kept == 0) return 1;
  // Only the end is needed, so the rest goes now and then.
  if (said->kept > 0 && said->size > said->kept + (1 << 16)) {
    memmove(said->bytes, said->bytes + said->size - said->kept, said->kept);
    said->size = said->kept;
  }
  if (said->size + count > said->room) {
    said->room = (said->size + count) * 2;
    said->bytes = realloc(said->bytes, said->room);
    if (!said->bytes) fault("out of memory");
  }
  memcpy(said->bytes + said->size, from, count);
  said->size += count;
  return 1;
}

static V kept_of(Said* said) {
  V size = said->kept >= 0 && said->size > said->kept ? said->kept : said->size;
  B* made = room_for_bytes(size);
  if (size) memcpy(made->d, said->bytes + said->size - size, size);
  V* pair = al(2);
  pair[0] = (V)made;
  pair[1] = said->total > size;
  return (V)pair;
}

static V copy_kept(V a) {
  if (!LEFT(a)) return a;
  if (moved(a)) return P(a)[0];
  V* p = al(2);
  p[0] = copy_block(P(a)[0]);
  p[1] = P(a)[1];
  return move(a, p);
}

static V copy_ended(V a) {
  if (!LEFT(a)) return a;
  if (moved(a)) return P(a)[0];
  V* p = al(3);
  p[0] = P(a)[0];
  p[1] = copy_kept(P(a)[1]);
  p[2] = copy_kept(P(a)[2]);
  return move(a, p);
}

static V ended_with(ChildRun* run, V code) {
  V* all = al(3);
  all[0] = code;
  all[1] = kept_of(&run->output);
  all[2] = kept_of(&run->errors);
  return succeed((V)all, copy_ended);
}

static V not_started(V reason) { return failure("StartFailed", reason); }

static const char* const no_program = "there is no such program";
static const char* const not_on_path = "there is no such program in the folders of PATH";

// What runs beside this program, and the files that get its output, or 0. `is_apart` is one that is left alone.
static V start_beside(V program, V folder, V variables, V output, V errors, int is_apart, V* beside);
static void stop_beside(V beside);

static V no_folder(V folder) { return not_started(append(text_of_c("there is no folder "), folder)); }

// How long to wait for what comes next, and which limit that is.
typedef struct { V left; const char* limit; } Deadline;

static Deadline next_deadline(const ChildRun* run, V started, int has_ended) {
  Deadline next = { -1, 0 };
  V passed = passed_ms() - started;
  if (!has_ended && run->program_time >= 0) next = (Deadline){ run->program_time - passed, "TimedOut" };
  if (run->whole_time >= 0 && (!next.limit || run->whole_time - passed < next.left))
    next = (Deadline){ run->whole_time - passed, "OverallTimedOut" };
  if (next.left < 0 && next.limit) next.left = 0;
  return next;
}

#ifdef _WIN32
#include "child_process_windows.h"
#else
#include "child_process_linux.h"
#endif

static V child_now(V* given) {
  V limits[6], next = given[4];
  for (int i = 0; i < 6; i++, next = P(next)[1]) limits[i] = P(next)[0];
  ChildRun run = {
    .program_time = limits[0],
    .whole_time = limits[1],
    .output = { .kept = limits[2], .most = limits[4] },
    .errors = { .kept = limits[3], .most = limits[5] },
  };
  V answer = run_child(&run, given[0], given[1], given[2], BY(given[3]));
  free(run.output.bytes);
  free(run.errors.bytes);
  return answer;
}

static V ChildProcess_Raw_run(V words, V folder, V variables, V input, V limits) {
  static const Copier copies[] = { copy_texts, copy_maybe_text, copy_texts, copy_block, copy_words };
  V given[] = { words, folder, variables, input, limits };
  return asked_with(child_now, copies, 5, given);
}

static V ChildProcess_Raw_textOf(V bytes) { return text_of_bytes(BY(bytes)->d, BY(bytes)->n, 0); }

static V launch_now(V* given) {
  V beside, problem = start_beside(given[0], given[1], given[2], NOTHING, NOTHING, 1, &beside);
  return problem ? problem : succeed(0, same);
}

static V while_running_now(V* given) {
  V beside, problem = start_beside(given[0], given[1], given[2], given[3], given[4], 0, &beside);
  return problem ? problem : cleanup(stop_beside, beside, given[5]);
}

static V ChildProcess_Raw_thisProgram(void) { return asked(this_program_now, 0, 0, 0); }

static V ChildProcess_Raw_launch(V words, V folder, V variables) {
  static const Copier copies[] = { copy_texts, copy_maybe_text, copy_texts };
  V given[] = { words, folder, variables };
  return asked_with(launch_now, copies, 3, given);
}

static V ChildProcess_Raw_whileRunning(V words, V folder, V variables, V output, V errors, V body) {
  static const Copier copies[] = {
    copy_texts, copy_maybe_text, copy_texts, copy_maybe_text, copy_maybe_text, copy_task,
  };
  V given[] = { words, folder, variables, output, errors, body };
  return asked_with(while_running_now, copies, 6, given);
}

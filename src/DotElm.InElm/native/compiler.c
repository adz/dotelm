// The compiler as a program: `compiler WANTED LIBRARY-FILES -- FILES` writes a program in C, or says what is wrong.
// It goes after the C that `Compiler.compiled` becomes.

static void write_text(V t, FILE* to) {
  size_t size;
  unsigned char* bytes = bytes_of_text(t, &size, 0);
  fwrite(bytes, 1, size, to);
  free(bytes);
}

#ifndef _WIN32
static FILE* file_to_read(const char* path) { return fopen(path, "rb"); }
#endif

static V text_of_file(const char* path) {
  FILE* file = file_to_read(path);
  if (!file) fault(path);
  fseek(file, 0, SEEK_END);
  size_t size = ftell(file);
  rewind(file);
  unsigned char* all = malloc(size + 1);
  if (!all || fread(all, 1, size, file) != size) fault(path);
  fclose(file);
  V text = text_of_bytes(all, size, 0);
  free(all);
  return text;
}

// Each is NAME=PATH: the name that the compiler knows the file by, and where it is. One without a name has its path.
static V files(char** first, char** end) {
  V all = 0;
  while (end-- > first) {
    char* path = strchr(*end, '=');
    if (path) *path++ = 0;
    V* one = al(2);
    one[0] = text_of_c(*end);
    one[1] = text_of_file(path ? path : *end);
    all = cons((V)one, all);
  }
  return all;
}

// One line of any length, without its end.
static char* line_of_input(size_t* size) {
  static char* line;
  static size_t room;
  ssize_t read = getline(&line, &room, stdin);
  if (read < 0) fault("the answer ended");
  *size = read && line[read - 1] == '\n' ? read - 1 : read;
  return line;
}

// As many answers as there were questions, each a line.
static V answers(void) {
  size_t size;
  long count = atol(line_of_input(&size));
  V* all = malloc((count + 1) * 8);
  for (long i = 0; i < count; i++) {
    char* line = line_of_input(&size);
    all[i] = text_of_bytes((unsigned char*)line, size, 0);
  }
  V list = 0;
  while (count-- > 0) list = cons(all[count], list);
  free(all);
  return list;
}

#include "memory.h"

// A whole number that the user chose, or 0. The tool has refused all others by now.
static size_t chosen(const char* name) {
  char* text = getenv(name);
  return text ? strtoull(text, 0, 10) : 0;
}

// What it may use at most, in bytes: what the user chose, or three quarters of what is free when it starts. A fault of
// ours, or a very large project, ends the compiler then and not whatever else the computer is doing.
static size_t most_memory(void) {
#ifdef MOST_MEMORY
  return MOST_MEMORY;
#else
  size_t megabytes = chosen("DOTELM_MEMORY");
  return megabytes ? megabytes << 20 : free_memory("") / 4 * 3;
#endif
}

static void* watch_memory(void* unused) {
  size_t most = most_memory();
  const char* reason = chosen("DOTELM_MEMORY")
                           ? "DOTELM_MEMORY allows no more. Set it higher"
                           : "That is three quarters of what was free. Close other programs, set DOTELM_MEMORY higher";
  for (;;) {
    if (used_memory() > most) {
      fprintf(stderr, "The compiler was stopped, because it needed more than %zu MB of memory. %s, or give it a smaller "
                      "part of the project.\n", most >> 20, reason);
      _exit(3);
    }
    usleep(20000);
  }
}

static void set_limits(void) {
  asked_threads = chosen("DOTELM_THREADS");
  Thread made;
  if (start_thread(&made, watch_memory, 0)) let_go(made);
}

// The cases of `Compiler.Reply`, in its order.
enum { ASKS, ENDS, STAYS };

// What the next round needs: the word for this one, and the function for the answers.
static V copy_reply(V a) {
  if (!LEFT(a)) return a;
  int asks = P(a)[0] != ENDS;
  return three_words(P(a)[0], asks ? copy_text(P(a)[1]) : P(a)[1], asks ? copy_function(P(a)[2]) : copy_text(P(a)[2]));
}

// STAYING
// After its first check the compiler waits for questions, each about the same project with some files changed. Nothing of
// one question stays for the next, so an answer can't depend on the questions before it. On Linux a copy of the program
// answers and ends, with all that it made. Windows has no such copies. There the same program answers, and then goes on
// from where its memory was: no value ever changes, so what was there before the question is as it was. A fault in one
// answer ends it, and whoever asked starts another.

// A question is a number of lines, then those lines: the words, and NAME=PATH for each file that is new or changed.
static V question(char** lines, long count) {
  V all = 0;
  for (long i = count; --i > 0;) {
    char* path = strchr(lines[i], '=');
    if (!path) fault(lines[i]);
    *path++ = 0;
    all = cons(text_of_c(lines[i]), cons(text_of_file(path), all));
  }
  return cons(text_of_c(lines[0]), all);
}

#ifndef _WIN32
#include <sys/wait.h>

// The threads of a program are not copied with it.
static void without_threads(void) {
  threads = busy = 0;
  job_number = 0;
  job_lock = (pthread_mutex_t)PTHREAD_MUTEX_INITIALIZER;
  job_is_there = job_is_done = (pthread_cond_t)PTHREAD_COND_INITIALIZER;
}
#endif

// Whoever asks a compiler that stays gets one line each time: `?` with questions that have to be answered first, or
// whether the answer is good and the answer. The text has no line ends of its own.
static void say(char mark, V text) {
  size_t size;
  unsigned char* bytes = bytes_of_text(text, &size, 0);
  putchar(mark);
  putchar(' ');
  for (size_t i = 0; i < size; i++) {
    unsigned char c = bytes[i];
    if (c == '\\' || c == '\n' || c == '\r') putc_unlocked('\\', stdout);
    putc_unlocked(c == '\n' ? 'n' : c == '\r' ? 'r' : c, stdout);
  }
  putc_unlocked('\n', stdout);
  fflush(stdout);
  free(bytes);
}

static void answer_question(V answer, char** lines, long count) {
  V given = question(lines, count), reply = ap(answer, 1, &given);
  while (P(reply)[0] == ASKS) {
    say('?', P(reply)[1]);
    V told = answers();
    reply = ap(P(reply)[2], 1, &told);
  }
  say(P(reply)[1] ? '1' : '0', P(reply)[2]);
}

#ifdef _WIN32
static void answer_apart(V answer, char** lines, long count) {
  V* before = next_free;
  answer_question(answer, lines, count);
  if ((next_free - before) * 8 > LARGE) {
    give_memory_back(before, next_free);
    free_end = ready(before, area_end);
  }
  next_free = before;
}
#else
static void answer_apart(V answer, char** lines, long count) {
  pid_t copy = fork();
  if (copy < 0) fault("no room for a copy");
  if (!copy) {
    without_threads();
    set_limits();
    answer_question(answer, lines, count);
    _exit(0);
  }
  int end = 0;
  while (waitpid(copy, &end, 0) < 0) {}
  // It has said why on the error output.
  if (end) {
    puts("0 ");
    fflush(stdout);
  }
}
#endif

static int stay(V answer) {
  for (;;) {
    char* line = 0;
    size_t room = 0;
    if (getline(&line, &room, stdin) < 0) return 0;
    long count = atol(line);
    char** lines = malloc((count + 1) * sizeof *lines);
    if (count < 1 || !lines) fault("no question");
    for (long i = 0; i < count; i++) {
      size_t size;
      lines[i] = strdup(line_of_input(&size));
      if (strlen(lines[i]) && lines[i][strlen(lines[i]) - 1] == '\n') lines[i][strlen(lines[i]) - 1] = 0;
    }
    answer_apart(answer, lines, count);
    for (long i = 0; i < count; i++) free(lines[i]);
    free(lines);
    free(line);
  }
}

static int main_program(int count, char** given) {
  int split = 2;
  while (split < count && strcmp(given[split], "--")) split++;
  if (split >= count) {
    fputs("usage: compiler WANTED LIBRARY-FILES -- FILES\n", stderr);
    return 2;
  }
  set_limits();
  start();
  V wanted = text_of_c(given[1]);
  V reply = MAIN(wanted, files(given + 2, given + split), files(given + split + 1, given + count));
  int stays = !strncmp(given[1], "stay", 4);
  // What was read and checked before the first question stays. What a later round makes is only kept when the next one
  // needs it: the search for missing rules goes through the whole program for every change that it tries.
  begin();
  // An empty line ends the questions.
  while (P(reply)[0] == ASKS) {
    if (stays) {
      say('?', P(reply)[1]);
    } else {
      write_text(P(reply)[1], stdout);
      fputs("\n", stdout);
      fflush(stdout);
    }
    V told = answers();
    reply = ap(P(reply)[2], 1, &told);
    if (next_free - areas[current] > enough) {
      V* end = change_area();
      reply = copy_reply(reply);
      left_behind(end);
    }
  }
  if (P(reply)[0] == STAYS) {
    say('1', P(reply)[1]);
    return stay(P(reply)[2]);
  }
  write_text(P(reply)[2], P(reply)[1] ? stdout : stderr);
  return P(reply)[1] ? 0 : 1;
}

int main(int count, char** given) {
#ifdef _WIN32
  given = own_words(&count);
#endif
  return deeply(main_program, count, given);
}

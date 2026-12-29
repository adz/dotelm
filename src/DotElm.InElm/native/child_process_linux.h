#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <sys/syscall.h>
#include <sys/wait.h>

extern char** environ;

static char* whole_path(const char* path) {
  char* whole;
  if (*path == '/') whole = strdup(path);
  else {
    char* here = getcwd(0, 0);
    if (!here || asprintf(&whole, "%s/%s", here, path) < 0) whole = 0;
    free(here);
  }
  if (!whole) fault("out of memory");
  return whole;
}

static int can_run(const char* path) {
  struct stat about;
  return !stat(path, &about) && S_ISREG(about.st_mode) && about.st_mode & 0111;
}

// Gives 0 and why there is none.
static char* program_at(const char* name, const char** why) {
  if (strchr(name, '/')) {
    if (can_run(name)) return whole_path(name);
    *why = is_there(name) && !is_folder(name) ? "it may not be run" : no_program;
    return 0;
  }
  const char* folders = getenv("PATH");
  for (const char* at = folders ? folders : ""; *at;) {
    size_t size = strcspn(at, ":");
    char* path;
    if (size && asprintf(&path, "%.*s/%s", (int)size, at, name) >= 0) {
      char* whole = can_run(path) ? whole_path(path) : 0;
      free(path);
      if (whole) return whole;
    }
    at += size;
    at += *at == ':';
  }
  *why = not_on_path;
  return 0;
}

static void free_words(char** words) {
  for (char** at = words; *at; at++) free(*at);
  free(words);
}

static char** words_of(V list) {
  V count = list_length(list);
  char** words = calloc(count + 1, sizeof *words);
  if (!words) fault("out of memory");
  for (V i = 0; i < count; i++, list = P(list)[1]) words[i] = path_of(P(list)[0]);
  return words;
}

static size_t name_size(const char* variable) { return strcspn(variable, "="); }

// The caller's variables with the changes. `changes` has `NAME=value`, or `NAME` for one that goes. The words belong to
// `environ` and `changes`.
static char** variables_with(char** changes) {
  size_t count = 0, more = 0, made = 0;
  while (environ && environ[count]) count++;
  while (changes[more]) more++;
  char** all = calloc(count + more + 1, sizeof *all);
  if (!all) fault("out of memory");
  for (size_t i = 0; i < count; i++) {
    size_t size = name_size(environ[i]);
    int is_changed = 0;
    for (size_t k = 0; k < more && !is_changed; k++)
      is_changed = name_size(changes[k]) == size && !strncmp(changes[k], environ[i], size);
    if (!is_changed) all[made++] = environ[i];
  }
  for (size_t k = 0; k < more; k++)
    if (changes[k][name_size(changes[k])]) all[made++] = changes[k];
  return all;
}

static pid_t parent_of(const char* number) {
  char path[64], line[512];
  snprintf(path, sizeof path, "/proc/%.20s/stat", number);
  int file = open(path, O_RDONLY | O_CLOEXEC);
  if (file < 0) return 0;
  ssize_t size = read(file, line, sizeof line - 1);
  close(file);
  if (size <= 0) return 0;
  line[size] = 0;
  // The name of the program comes before, in brackets, and may have brackets itself.
  const char* after = strrchr(line, ')');
  int parent = 0;
  return after && sscanf(after + 1, " %*c %d", &parent) == 1 ? parent : 0;
}

// A program and all that it started. It is halted first, so that it starts nothing more meanwhile.
static void stop_tree(pid_t program) {
  if (kill(program, SIGSTOP)) return;
  DIR* all = opendir("/proc");
  for (struct dirent* one; all && (one = readdir(all));)
    if (*one->d_name >= '1' && *one->d_name <= '9' && parent_of(one->d_name) == program) stop_tree(atoi(one->d_name));
  if (all) closedir(all);
  kill(program, SIGKILL);
}

// `ending` is a file that can be read once the program has ended. Before Linux 5.3 there is none.
typedef struct { int input, output, errors, ending, has_ended, status; pid_t program; } Child;

static void shut(int* file) {
  if (*file >= 0) close(*file);
  *file = -1;
}

// Gives 0, or the number of what went wrong.
static int start_child(Child* child, const char* path, char** words, char** variables, const char* folder) {
  int input[2] = { -1, -1 }, output[2] = { -1, -1 }, errors[2] = { -1, -1 }, why = 0;
  if (pipe2(input, O_CLOEXEC) || pipe2(output, O_CLOEXEC) || pipe2(errors, O_CLOEXEC)) why = errno;
  posix_spawn_file_actions_t files;
  posix_spawnattr_t how;
  sigset_t usual;
  posix_spawn_file_actions_init(&files);
  posix_spawnattr_init(&how);
  sigemptyset(&usual);
  sigaddset(&usual, SIGPIPE);
  posix_spawnattr_setsigdefault(&how, &usual);
  posix_spawnattr_setflags(&how, POSIX_SPAWN_SETSIGDEF);
  if (!why && folder) why = posix_spawn_file_actions_addchdir_np(&files, folder);
  if (!why) why = posix_spawn_file_actions_adddup2(&files, input[0], 0);
  if (!why) why = posix_spawn_file_actions_adddup2(&files, output[1], 1);
  if (!why) why = posix_spawn_file_actions_adddup2(&files, errors[1], 2);
  if (!why) why = posix_spawn(&child->program, path, &files, &how, words, variables);
  posix_spawn_file_actions_destroy(&files);
  posix_spawnattr_destroy(&how);
  shut(&input[0]);
  shut(&output[1]);
  shut(&errors[1]);
  if (why) {
    shut(&input[1]);
    shut(&output[0]);
    shut(&errors[0]);
    return why;
  }
  child->input = input[1];
  child->output = output[0];
  child->errors = errors[0];
  fcntl(child->input, F_SETFL, O_NONBLOCK);
  fcntl(child->output, F_SETFL, O_NONBLOCK);
  fcntl(child->errors, F_SETFL, O_NONBLOCK);
  child->ending = syscall(SYS_pidfd_open, child->program, 0);
  return 0;
}

static int is_busy(int why) { return why == EAGAIN || why == EINTR; }

// Writes what fits. A program may end its input before it has read all, which is no failure.
static void feed(int* file, const B* input, V* written) {
  while (*written < input->n) {
    ssize_t count = write(*file, input->d + *written, input->n - *written);
    if (count < 0 && is_busy(errno)) return;
    if (count < 0) break;
    *written += count;
  }
  shut(file);
}

// Reads what is there. Gives 0 when too much came.
static int drain(int* file, Said* said) {
  unsigned char bytes[1 << 16];
  for (;;) {
    ssize_t count = read(*file, bytes, sizeof bytes);
    if (count > 0) {
      if (!take(said, bytes, count)) return 0;
      continue;
    }
    if (count < 0 && is_busy(errno)) return 1;
    shut(file);
    return 1;
  }
}

static void look_for_end(Child* child, int how) {
  pid_t found;
  while ((found = waitpid(child->program, &child->status, how)) < 0 && errno == EINTR) {}
  child->has_ended = !!found;
}

// Follows the program to its end and gives 0, or stops it and says which limit it broke.
static V follow(Child* child, ChildRun* run, const B* input) {
  V started = passed_ms(), written = 0;
  while (!child->has_ended || child->output >= 0 || child->errors >= 0) {
    Deadline next = next_deadline(run, started, child->has_ended);
    if (next.limit && !next.left) return failure(next.limit, (V)&empty_text);
    int longest = !child->has_ended && child->ending < 0 ? 10 : 1000000;
    struct pollfd all[] = {
      { child->input, POLLOUT, 0 }, { child->output, POLLIN, 0 }, { child->errors, POLLIN, 0 },
      { child->has_ended ? -1 : child->ending, POLLIN, 0 },
    };
    poll(all, 4, next.limit && next.left < longest ? (int)next.left : longest);
    if (all[0].revents) feed(&child->input, input, &written);
    if (all[1].revents && !drain(&child->output, &run->output)) return failure("OutputTooLarge", text_of_c("stdout"));
    if (all[2].revents && !drain(&child->errors, &run->errors)) return failure("OutputTooLarge", text_of_c("stderr"));
    if (!child->has_ended && (all[3].revents || child->ending < 0)) look_for_end(child, WNOHANG);
    if (child->has_ended) shut(&child->input);
  }
  return 0;
}

static V run_child(ChildRun* run, V program, V folder, V variables, const B* input) {
  const char* why = 0;
  char *place = folder == NOTHING ? 0 : path_of(P(folder)[1]), **words = words_of(program);
  char *path = program_at(words[0], &why), **changes = words_of(variables), **all = variables_with(changes);
  Child child = { -1, -1, -1, -1 };
  V answer = !path ? not_started(text_of_c(why)) : place && !is_folder(place) ? no_folder(P(folder)[1]) : 0;
  if (!answer) {
    // As on .NET, the program sees its whole path as its name.
    free(words[0]);
    words[0] = strdup(path);
    int problem = start_child(&child, path, words, all, place);
    if (problem) answer = not_started(text_of_c(strerror(problem)));
  }
  if (!answer) {
    // Writing to a program that no longer reads would end this one.
    struct sigaction before, ignored = { .sa_handler = SIG_IGN };
    sigaction(SIGPIPE, &ignored, &before);
    answer = follow(&child, run, input);
    if (!child.has_ended) {
      stop_tree(child.program);
      look_for_end(&child, 0);
    }
    int by_signal = WIFSIGNALED(child.status);
    if (!answer) answer = ended_with(run, by_signal ? 128 + WTERMSIG(child.status) : WEXITSTATUS(child.status));
    shut(&child.input);
    shut(&child.output);
    shut(&child.errors);
    shut(&child.ending);
    sigaction(SIGPIPE, &before, 0);
  }
  free(all);
  free_words(changes);
  free_words(words);
  free(path);
  free(place);
  return answer;
}

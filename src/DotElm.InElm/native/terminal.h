// The module Terminal: what the program was started with, its input and its output.
#ifndef _WIN32
#include <signal.h>
#include <unistd.h>

static char** given_arguments;
static int given_count;

static V failed_because(const char* why) { return fail(text_of_c(why), copy_text); }

static struct {
  unsigned char bytes[1 << 16];
  size_t at, end;
  int started, ended, after_return, problem;
} input;

// The next byte, or -1 at the end.
static int next_byte(void) {
  while (input.at == input.end) {
    if (input.ended) return -1;
    ssize_t got = read(0, input.bytes, sizeof input.bytes);
    if (got < 0 && errno == EINTR) continue;
    if (got < 0) input.problem = errno;
    if (got <= 0) {
      input.ended = 1;
      return -1;
    }
    input.at = 0;
    input.end = got;
  }
  return input.bytes[input.at++];
}

// Reads up to a line break, or everything. A line may end with \n, \r or both.
static V read_text(int only_a_line, int* found) {
  size_t size = 0, room = 256;
  unsigned char* read = malloc(room);
  if (!read) fault("out of memory");
  *found = 0;
  for (int byte; (byte = next_byte()) >= 0;) {
    int is_rest = input.after_return && byte == '\n';
    input.after_return = 0;
    if (only_a_line && is_rest) continue;
    *found = 1;
    if (only_a_line && (byte == '\n' || byte == '\r')) {
      input.after_return = byte == '\r';
      break;
    }
    if (size == room && !(read = realloc(read, room *= 2))) fault("out of memory");
    read[size++] = byte;
  }
  // A mark that says that this is UTF-8 is no part of the text.
  int mark = !input.started && size >= 3 && memcmp(read, "\xEF\xBB\xBF", 3) == 0 ? 3 : 0;
  input.started = 1;
  V made = text_of_bytes(read + mark, size - mark, 0);
  free(read);
  return made;
}

static V read_line_now(V* none) {
  int found;
  V line = read_text(1, &found);
  if (input.problem) return failed_because(strerror(input.problem));
  return succeed(found ? just(line) : NOTHING, copy_maybe_text);
}

static V read_all_now(V* none) {
  int found;
  V all = read_text(0, &found);
  if (input.problem) return failed_because(strerror(input.problem));
  return succeed(all, copy_text);
}

static V arguments_now(V* none) {
  V all = 0;
  for (int i = given_count; i-- > 0;) all = cons(text_of_c(given_arguments[i]), all);
  return succeed(all, copy_texts);
}

// Whoever read the output has gone, so there is nothing left to do, and nothing wrong.
static V written(int to, V t, const char* end) {
  size_t size;
  unsigned char* bytes = bytes_of_text(t, &size, 0);
  bytes[size] = *end;
  size += *end != 0;
  for (size_t done = 0; done < size;) {
    ssize_t now = write(to, bytes + done, size - done);
    if (now >= 0) done += now;
    else if (errno == EPIPE) exit(0);
    else if (errno != EINTR) {
      free(bytes);
      return failed_because(strerror(errno));
    }
  }
  free(bytes);
  return succeed(0, same);
}

static V write_now(V* given) { return written(1, given[0], ""); }
static V write_line_now(V* given) { return written(1, given[0], "\n"); }
static V write_error_now(V* given) { return written(2, given[0], ""); }

static V Terminal_arguments(void) { return asked(arguments_now, 0, 0, 0); }
static V Terminal_readLine(void) { return asked(read_line_now, 0, 0, 0); }
static V Terminal_readAll(void) { return asked(read_all_now, 0, 0, 0); }
static V Terminal_write(V t) { return asked(write_now, 1, t, 0); }
static V Terminal_writeLine(V t) { return asked(write_line_now, 1, t, 0); }
static V Terminal_writeError(V t) { return asked(write_error_now, 1, t, 0); }
static V Terminal_command(V work) { return work; }

// Runs a command, and gives its exit code.
static int run_command(V command, int count, char** arguments) {
  given_count = count - 1;
  given_arguments = arguments + 1;
  signal(SIGPIPE, SIG_IGN);
  V* result = P(carry_out(command));
  if (result[0] == DONE) return (int)result[1];
  written(2, result[1], "\n");
  return 1;
}
#endif

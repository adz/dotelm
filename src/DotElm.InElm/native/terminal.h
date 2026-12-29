// The module Terminal: what the program was started with, its input and its output.
#ifndef _WIN32
#include <signal.h>
#include <unistd.h>
static char** given_arguments;
#else
static wchar_t** given_arguments;
#endif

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
#ifdef _WIN32
    static wchar_t high_surrogate;
    DWORD mode;
    HANDLE handle = GetStdHandle(STD_INPUT_HANDLE);
    ssize_t got;
    if (GetConsoleMode(handle, &mode)) {
      wchar_t wide_buffer[4096];
      DWORD count = 0, prefix = high_surrogate ? 1 : 0;
      wide_buffer[0] = high_surrogate;
      if (!ReadConsoleW(handle, wide_buffer + prefix, 4096 - prefix, &count, 0)) {
        input.problem = EIO;
        return -1;
      }
      high_surrogate = 0;
      if (count) {
        count += prefix;
        if (wide_buffer[count - 1] >= 0xD800 && wide_buffer[count - 1] <= 0xDBFF) {
          high_surrogate = wide_buffer[--count];
          if (!count) continue;
        }
        got = WideCharToMultiByte(CP_UTF8, 0, wide_buffer, count, (char*)input.bytes, sizeof input.bytes, 0, 0);
      } else if (prefix) {
        memcpy(input.bytes, "\xEF\xBF\xBD", 3);
        got = 3;
      } else got = 0;
    } else got = _read(0, input.bytes, sizeof input.bytes);
#else
    ssize_t got = read(0, input.bytes, sizeof input.bytes);
#endif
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
  for (int index = given_count; index-- > 0;) {
#ifdef _WIN32
    all = cons(text_of_wide(given_arguments[index]), all);
#else
    all = cons(text_of_c(given_arguments[index]), all);
#endif
  }
  return succeed(all, copy_texts);
}

// Whoever read the output has gone, so there is nothing left to do, and nothing wrong.
static V written(int to, V t, const char* end) {
#ifdef _WIN32
  DWORD mode;
  HANDLE handle = GetStdHandle(to == 1 ? STD_OUTPUT_HANDLE : STD_ERROR_HANDLE);
  if (GetConsoleMode(handle, &mode)) {
    S* value = TX(t);
    for (V done = 0; done < value->n;) {
      DWORD count = value->n - done > 4096 ? 4096 : (DWORD)(value->n - done), made;
      if (done + count < value->n && value->d[done + count - 1] >= 0xD800 && value->d[done + count - 1] <= 0xDBFF)
        count--;
      if (!WriteConsoleW(handle, value->d + done, count, &made, 0) || !made)
        return failed_because("writing to the console failed");
      done += made;
    }
    DWORD made;
    if (*end && !WriteConsoleW(handle, L"\r\n", 2, &made, 0)) return failed_because("writing to the console failed");
    return succeed(0, same);
  }
#endif
  size_t size;
  unsigned char* bytes = bytes_of_text(t, &size, 0);
  bytes[size] = *end;
  size += *end != 0;
  for (size_t done = 0; done < size;) {
#ifdef _WIN32
    ssize_t now = _write(to, bytes + done, size - done > 1 << 20 ? 1 << 20 : (unsigned)(size - done));
#else
    ssize_t now = write(to, bytes + done, size - done);
#endif
    if (now > 0) done += now;
    else if (!now) {
      free(bytes);
      return failed_because("writing to the terminal made no progress");
    }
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
#ifdef _WIN32
  _setmode(0, _O_BINARY);
  _setmode(1, _O_BINARY);
  _setmode(2, _O_BINARY);
  wchar_t** words = CommandLineToArgvW(GetCommandLineW(), &count);
  if (!words) fault("reading the command line failed");
  given_arguments = words + 1;
#else
  given_arguments = arguments + 1;
  signal(SIGPIPE, SIG_IGN);
#endif
  given_count = count - 1;
  V* result = P(carry_out(command));
#ifdef _WIN32
  LocalFree(words);
#endif
  if (result[0] == DONE) return (int)result[1];
  written(2, result[1], "\n");
  return 1;
}

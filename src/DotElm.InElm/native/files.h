// The module FileSystem. A replacement is visible only after its new contents are complete.
#include "tasks.h"

static V file_problem(const char* what, V path, const char* why) {
  V start = append(append(text_of_c(what), text_of_c(" ")), append(path, text_of_c(": ")));
  return fail(append(start, text_of_c(why)), copy_text);
}

static V run_itself(V closure) { return P(closure)[0]; }
static const Code itself_code = { run_itself, 0 };
static const V itself[3] = { (V)&itself_code, 1, 0 };

#ifdef _WIN32
#include "files_windows.h"
#else
#include <dirent.h>
#include <fcntl.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <unistd.h>

typedef char PathUnit;

static char* path_of(V path) {
  size_t size;
  return (char*)bytes_of_text(path, &size, 0);
}

static V path_text(const char* path) { return text_of_c(path); }
static V system_problem(const char* what, V path) { return file_problem(what, path, strerror(errno)); }

// Keep the same spelling as GetFullPath on .NET, including the names of directory links.
static char* absolute_path(const char* path) {
  char* whole;
  if (*path == '/') whole = strdup(path);
  else {
    char* current = getcwd(0, 0);
    if (!current) return 0;
    whole = malloc(strlen(current) + strlen(path) + 2);
    if (whole) sprintf(whole, "%s/%s", current, path);
    free(current);
  }
  if (!whole) fault("out of memory");
  char* from = whole + 1;
  char* into = whole + 1;
  while (*from) {
    while (*from == '/') from++;
    size_t size = strcspn(from, "/");
    if (!size) break;
    int at_end = from[size] == 0;
    if (size == 2 && !memcmp(from, "..", 2)) {
      if (into > whole + 1) while (--into > whole + 1 && into[-1] != '/') {}
    } else if (size != 1 || *from != '.') {
      memmove(into, from, size);
      into += size;
      *into++ = '/';
    }
    if (at_end) break;
    from += size;
  }
  into[into > whole + 1 ? -1 : 0] = 0;
  return whole;
}

static char* lock_path(char* path) { return absolute_path(path); }

static int climb(char* path) {
  char* last = strrchr(path, '/');
  if (last == path && !last[1]) return 0;
  last[last == path ? 1 : 0] = 0;
  return 1;
}

static int has_child(const char* folder, const char* name) {
  char* child = malloc(strlen(folder) + strlen(name) + 2);
  if (!child) fault("out of memory");
  sprintf(child, "%s/%s", folder, name);
  struct stat info;
  int found = !stat(child, &info);
  free(child);
  return found;
}

// What is in a folder is on the disk only when the folder is.
static int keep_folder(const char* path) {
  const char* end = strrchr(path, '/');
  char* folder = end ? strndup(path, end == path ? 1 : end - path) : strdup(".");
  if (!folder) fault("out of memory");
  int file = open(folder, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  free(folder);
  if (file < 0) return -1;
  int result = fsync(file), why = errno;
  close(file);
  errno = why;
  return result;
}

static int make_folders(char* path) {
  for (char* end = path + 1; (end = strchr(end, '/')); end++) {
    *end = 0;
    int is_made = mkdir(path, 0777) == 0;
    int is_wrong = !is_made && errno != EEXIST;
    int is_kept = !is_made || keep_folder(path) == 0;
    *end = '/';
    if (is_wrong || !is_kept) return -1;
  }
  return 0;
}

static int write_all(int file, const unsigned char* bytes, size_t size, off_t at) {
  while (size) {
    ssize_t now = pwrite(file, bytes, size, at);
    if (now < 0 && errno == EINTR) continue;
    if (now <= 0) return -1;
    bytes += now;
    size -= now;
    at += now;
  }
  return 0;
}

// The end of the last finished line, or -1.
static off_t finished(int file) {
  unsigned char part[4096];
  off_t end = lseek(file, 0, SEEK_END);
  while (end > 0) {
    size_t count = end < (off_t)sizeof part ? end : sizeof part;
    ssize_t got = pread(file, part, count, end - count);
    if (got < 0 && errno == EINTR) continue;
    if (got != (ssize_t)count) return -1;
    for (size_t index = count; index-- > 0;)
      if (part[index] == '\n') return end - count + index + 1;
    end -= count;
  }
  return end;
}

static int append_to(char* path, const unsigned char* line, size_t size) {
  if (make_folders(path)) return -1;
  int is_new = access(path, F_OK) != 0;
  int file = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0666);
  if (file < 0) return -1;
  off_t end = flock(file, LOCK_EX | LOCK_NB) ? -1 : finished(file);
  int is_wrong = end < 0 || ftruncate(file, end) || write_all(file, line, size, end) || fsync(file);
  int why = errno;
  if (close(file) && !is_wrong) return -1;
  errno = why;
  return is_wrong ? -1 : is_new ? keep_folder(path) : 0;
}

// Gives 1 and what is in the file, 0 when there is none, or -1.
static int bytes_of_file(char* path, unsigned char** bytes, size_t* size) {
  int file = open(path, O_RDONLY | O_CLOEXEC);
  if (file < 0) return errno == ENOENT || errno == ENOTDIR ? 0 : -1;
  size_t room = 1 << 16;
  *bytes = malloc(room);
  *size = 0;
  for (;;) {
    if (!*bytes) fault("out of memory");
    ssize_t got = read(file, *bytes + *size, room - *size);
    if (got < 0 && errno == EINTR) continue;
    if (got <= 0) {
      int why = errno;
      close(file);
      if (got < 0) free(*bytes);
      errno = why;
      return got < 0 ? -1 : 1;
    }
    *size += got;
    if (*size == room) *bytes = realloc(*bytes, room *= 2);
  }
}

static int replace_with(char* path, const unsigned char* bytes, size_t size) {
  if (make_folders(path)) return -1;
  char* other = malloc(strlen(path) + 32);
  if (!other) fault("out of memory");
  sprintf(other, "%s.%ld.new", path, (long)getpid());
  int file = open(other, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0666);
  struct stat old;
  int is_wrong = file < 0 || (stat(path, &old) == 0 && fchmod(file, old.st_mode & 07777)) || write_all(file, bytes, size, 0)
                 || fsync(file);
  int why = errno;
  if (file >= 0 && close(file) && !is_wrong) is_wrong = 1, why = errno;
  if (!is_wrong && rename(other, path)) is_wrong = 1, why = errno;
  if (is_wrong && file >= 0) unlink(other);
  free(other);
  errno = why;
  return is_wrong ? -1 : keep_folder(path);
}

static int remove_file(char* path) {
  return unlink(path) && errno != ENOENT && errno != ENOTDIR ? -1 : 0;
}

static V names_now(V* given) {
  char* path = path_of(given[0]);
  DIR* folder = opendir(path);
  int why = errno;
  free(path);
  if (!folder && (why == ENOENT || why == ENOTDIR)) return succeed(0, copy_texts);
  if (!folder) return file_problem("listing", given[0], strerror(why));
  V found = 0;
  struct stat info;
  errno = 0;
  for (struct dirent* one; (one = readdir(folder)); errno = 0)
    if (one->d_name[0] != '.' && fstatat(dirfd(folder), one->d_name, &info, 0) == 0 && !S_ISDIR(info.st_mode))
      found = cons(text_of_c(one->d_name), found);
  why = errno;
  closedir(folder);
  if (why) return file_problem("listing", given[0], strerror(why));
  return succeed(sort_by((V)itself, found, text_compare), copy_texts);
}

static void release_file(V handle) { close((int)handle); }

static int try_file_lock(char* path, V* handle) {
  int file = open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0666);
  if (file < 0) return -1;
  int result;
  do result = flock(file, LOCK_EX | LOCK_NB); while (result && errno == EINTR);
  if (!result) {
    *handle = file;
    return 1;
  }
  int why = errno;
  close(file);
  errno = why;
  return why == EWOULDBLOCK ? 0 : -1;
}
#endif

static V append_line_now(V* given) {
  const char* what = "adding a line to";
  for (V index = 0; index < TX(given[1])->n; index++)
    if (TX(given[1])->d[index] == '\n') return file_problem(what, given[0], "a line can't have a line break in it");
  size_t size;
  unsigned char* line = bytes_of_text(given[1], &size, 1);
  if (!line) return file_problem(what, given[0], "it has half a character in it, which can't be written");
  line[size] = '\n';
  PathUnit* path = path_of(given[0]);
  V answer = append_to(path, line, size + 1) ? system_problem(what, given[0]) : succeed(0, same);
  free(path);
  free(line);
  return answer;
}

static V whole_text(const unsigned char* bytes, size_t size) {
  int mark = size >= 3 && memcmp(bytes, "\xEF\xBB\xBF", 3) == 0 ? 3 : 0;
  return text_of_bytes(bytes + mark, size - mark, 1);
}

static V read_file(V name, int lines_only) {
  PathUnit* path = path_of(name);
  unsigned char* bytes;
  size_t size;
  int found = bytes_of_file(path, &bytes, &size);
  V answer = found < 0 ? system_problem("reading", name) : 0;
  free(path);
  if (found < 0) return answer;
  if (!found) return lines_only ? succeed(0, copy_texts) : succeed(NOTHING, copy_maybe_text);
  // The unfinished line goes first: it may end in the middle of a character.
  if (lines_only) while (size && bytes[size - 1] != '\n') size--;
  V whole = whole_text(bytes, size);
  free(bytes);
  if (!whole) return file_problem("reading", name, "it is not UTF-8 text");
  if (!lines_only) return succeed(just(whole), copy_maybe_text);
  V lines = 0;
  for (V end = TX(whole)->n - 1; end >= 0;) {
    V start = end;
    while (start > 0 && TX(whole)->d[start - 1] != '\n') start--;
    lines = cons(start == end ? (V)&empty_text : slice(start, end, whole), lines);
    end = start - 1;
  }
  return succeed(lines, copy_texts);
}

static V read_now(V* given) { return read_file(given[0], 0); }
static V read_lines_now(V* given) { return read_file(given[0], 1); }

static V replace_now(V* given) {
  size_t size;
  unsigned char* bytes = bytes_of_text(given[1], &size, 1);
  if (!bytes) return file_problem("writing", given[0], "it has half a character in it, which can't be written");
  PathUnit* path = path_of(given[0]);
  V answer = replace_with(path, bytes, size) ? system_problem("writing", given[0]) : succeed(0, same);
  free(path);
  free(bytes);
  return answer;
}

static V delete_now(V* given) {
  PathUnit* path = path_of(given[0]);
  V answer = remove_file(path) ? system_problem("deleting", given[0]) : succeed(0, same);
  free(path);
  return answer;
}

static int single_name(V name) {
  S* value = TX(name);
  if (!value->n || (value->n == 1 && value->d[0] == '.') ||
      (value->n == 2 && value->d[0] == '.' && value->d[1] == '.')) return 0;
  for (V index = 0; index < value->n; index++)
    if (value->d[index] == '/' || value->d[index] == '\\' || value->d[index] == ':' || !value->d[index]) return 0;
  return 1;
}

static V find_above_now(V* given) {
  if (!single_name(given[1])) return file_problem("looking above", given[0], "Name a single file or folder, not a path.");
  PathUnit *path = path_of(given[0]), *name = path_of(given[1]);
  PathUnit* here = absolute_path(path);
  V answer = here ? 0 : system_problem("looking above", given[0]);
  if (here) {
    do {
      if (has_child(here, name)) {
        answer = just(path_text(here));
        break;
      }
    } while (climb(here));
    answer = succeed(answer ? answer : NOTHING, copy_maybe_text);
  }
  free(here);
  free(path);
  free(name);
  return answer;
}

static V exclusively_now(V* given) {
  PathUnit *original = path_of(given[0]), *path = lock_path(original);
  free(original);
  if (!path) return system_problem("opening lock", given[0]);
  V answer = 0;
  V waiting = given[1], handle;
  if (make_folders(path)) answer = system_problem("making the lock folder for", given[0]);
  else for (;;) {
    int result = try_file_lock(path, &handle);
    if (result > 0) {
      answer = cleanup(release_file, handle, given[2]);
      break;
    }
    if (result < 0) {
      answer = system_problem("opening lock", given[0]);
      break;
    }
    if (waiting <= 0) {
      answer = file_problem("Lock", given[0], "timed out. Let the holder finish; use a local folder if this is a network share.");
      break;
    }
    V pause = waiting > 10 ? 10 : waiting;
    wait_milliseconds((double)pause);
    waiting -= pause;
  }
  free(path);
  return answer;
}

static V FileSystem_appendLine(V path, V line) { return asked(append_line_now, 2, path, line); }
static V FileSystem_readLines(V path) { return asked(read_lines_now, 1, path, 0); }
static V FileSystem_read(V path) { return asked(read_now, 1, path, 0); }
static V FileSystem_write(V path, V all) { return asked(replace_now, 2, path, all); }
static V FileSystem_delete(V path) { return asked(delete_now, 1, path, 0); }
static V FileSystem_names(V path) { return asked(names_now, 1, path, 0); }
static V FileSystem_findAbove(V folder, V name) { return asked(find_above_now, 2, folder, name); }

static V FileSystem_exclusively(V path, V milliseconds, V body) {
  static const Copier arguments[] = { copy_text, 0, copy_task };
  V given[] = { path, milliseconds, body };
  return asked_with(exclusively_now, arguments, 3, given);
}

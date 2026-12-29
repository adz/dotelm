// The module FileSystem. What is written is on the disk when the task is done, and nothing is left half written.
#include "tasks.h"
#ifndef _WIN32
#include <dirent.h>
#include <fcntl.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <unistd.h>

static V file_problem(const char* what, V path, const char* why) {
  V start = append(append(text_of_c(what), text_of_c(" ")), append(path, text_of_c(": ")));
  return fail(append(start, text_of_c(why)), copy_text);
}

static char* path_of(V path) {
  size_t size;
  return (char*)bytes_of_text(path, &size, 0);
}

// What is in a folder is on the disk only when the folder is.
static int keep_folder(const char* path) {
  const char* end = strrchr(path, '/');
  char* folder = end ? strndup(path, end == path ? 1 : end - path) : strdup(".");
  if (!folder) fault("out of memory");
  int file = open(folder, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  free(folder);
  if (file < 0) return -1;
  int result = fsync(file);
  close(file);
  return result;
}

static int make_folders(char* path) {
  for (char* end = path + 1; (end = strchr(end, '/')); end++) {
    *end = 0;
    int is_made = mkdir(path, 0777) == 0;
    int is_wrong = !is_made && errno != EEXIST && errno != EISDIR;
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
    for (size_t i = count; i-- > 0;)
      if (part[i] == '\n') return end - count + i + 1;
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

static V append_line_now(V* given) {
  const char* what = "adding a line to";
  for (V i = 0; i < TX(given[1])->n; i++)
    if (TX(given[1])->d[i] == '\n') return file_problem(what, given[0], "a line can't have a line break in it");
  size_t size;
  unsigned char* line = bytes_of_text(given[1], &size, 1);
  if (!line) return file_problem(what, given[0], "it has half a character in it, which can't be written");
  line[size] = '\n';
  char* path = path_of(given[0]);
  int result = append_to(path, line, size + 1), why = errno;
  free(path);
  free(line);
  return result ? file_problem(what, given[0], strerror(why)) : succeed(0, same);
}

// Gives 1 and what is in the file, 0 when there is none, or -1.
static int bytes_of_file(V name, unsigned char** bytes, size_t* size) {
  char* path = path_of(name);
  int file = open(path, O_RDONLY | O_CLOEXEC);
  free(path);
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

static V whole_text(const unsigned char* bytes, size_t size) {
  int mark = size >= 3 && memcmp(bytes, "\xEF\xBB\xBF", 3) == 0 ? 3 : 0;
  return text_of_bytes(bytes + mark, size - mark, 1);
}

static V read_now(V* given) {
  unsigned char* bytes;
  size_t size;
  int found = bytes_of_file(given[0], &bytes, &size);
  if (found < 0) return file_problem("reading", given[0], strerror(errno));
  if (!found) return succeed(NOTHING, copy_maybe_text);
  V whole = whole_text(bytes, size);
  free(bytes);
  return whole ? succeed(just(whole), copy_maybe_text) : file_problem("reading", given[0], "it is not UTF-8 text");
}

static V read_lines_now(V* given) {
  unsigned char* bytes;
  size_t size;
  int found = bytes_of_file(given[0], &bytes, &size);
  if (found < 0) return file_problem("reading", given[0], strerror(errno));
  if (!found) return succeed(0, copy_texts);
  // The unfinished line goes first: it may end in the middle of a character.
  while (size && bytes[size - 1] != '\n') size--;
  V whole = whole_text(bytes, size), lines = 0;
  free(bytes);
  if (!whole) return file_problem("reading", given[0], "it is not UTF-8 text");
  for (V end = TX(whole)->n - 1; end >= 0;) {
    V start = end;
    while (start > 0 && TX(whole)->d[start - 1] != '\n') start--;
    lines = cons(start == end ? (V)&empty_text : slice(start, end, whole), lines);
    end = start - 1;
  }
  return succeed(lines, copy_texts);
}

// Whoever reads the file gets all of the old text or all of the new.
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

static V replace_now(V* given) {
  size_t size;
  unsigned char* bytes = bytes_of_text(given[1], &size, 1);
  if (!bytes) return file_problem("writing", given[0], "it has half a character in it, which can't be written");
  char* path = path_of(given[0]);
  int result = replace_with(path, bytes, size), why = errno;
  free(path);
  free(bytes);
  return result ? file_problem("writing", given[0], strerror(why)) : succeed(0, same);
}

static V delete_now(V* given) {
  char* path = path_of(given[0]);
  int is_wrong = unlink(path) && errno != ENOENT && errno != ENOTDIR, why = errno;
  free(path);
  return is_wrong ? file_problem("deleting", given[0], strerror(why)) : succeed(0, same);
}

static V run_itself(V a) { return P(a)[0]; }
static const Code itself_code = { run_itself, 0 };
static const V itself[3] = { (V)&itself_code, 1, 0 };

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

static V FileSystem_appendLine(V path, V line) { return asked(append_line_now, 2, path, line); }
static V FileSystem_readLines(V path) { return asked(read_lines_now, 1, path, 0); }
static V FileSystem_read(V path) { return asked(read_now, 1, path, 0); }
static V FileSystem_write(V path, V all) { return asked(replace_now, 2, path, all); }
static V FileSystem_delete(V path) { return asked(delete_now, 1, path, 0); }
static V FileSystem_names(V path) { return asked(names_now, 1, path, 0); }
#endif

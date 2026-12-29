// Win32 paths are UTF-16 even when the contents of files are UTF-8.
#include <stddef.h>

typedef wchar_t PathUnit;

static wchar_t* path_of(V value) {
  size_t size = TX(value)->n;
  wchar_t* path = malloc((size + 1) * sizeof *path);
  if (!path) fault("out of memory");
  memcpy(path, TX(value)->d, size * sizeof *path);
  path[size] = 0;
  return path;
}

static V path_text(const wchar_t* path) { return text_of_wide(path); }

// What Windows says about the last thing that went wrong.
static V system_words(void) {
  DWORD error = GetLastError();
  wchar_t words[512];
  DWORD size = FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS,
                             0, error, 0, words, sizeof words / sizeof *words, 0);
  if (!size) {
    char code[40];
    snprintf(code, sizeof code, "Windows error %lu", (unsigned long)error);
    return text_of_c(code);
  }
  while (size && (words[size - 1] == '\n' || words[size - 1] == '\r')) words[--size] = 0;
  return path_text(words);
}

static V system_problem(void) {
  DWORD error = GetLastError();
  const char* kind = error == ERROR_ACCESS_DENIED ? "Unauthorized"
    : error == ERROR_PATH_NOT_FOUND || error == ERROR_FILE_NOT_FOUND || error == ERROR_DIRECTORY ? "DirectoryNotFound"
    : error == ERROR_FILENAME_EXCED_RANGE ? "PathTooLong"
    : error == ERROR_INVALID_NAME || error == ERROR_BAD_PATHNAME ? "InvalidPath" : "Io";
  return failure(kind, system_words());
}

static int is_missing(DWORD error) {
  return error == ERROR_FILE_NOT_FOUND || error == ERROR_PATH_NOT_FOUND || error == ERROR_DIRECTORY;
}

// Do not climb above a drive or a UNC share. GetFullPathNameW has already normalized separators.
static size_t root_size(const wchar_t* path) {
  if (path[0] != L'\\' || path[1] != L'\\') return 3;
  const wchar_t* server = path + 2;
  if (!wcsncmp(path, L"\\\\?\\UNC\\", 8)) server = path + 8;
  else if (!wcsncmp(path, L"\\\\?\\", 4)) return 7;
  const wchar_t* split = wcschr(server, L'\\');
  if (split) split = wcschr(split + 1, L'\\');
  return split ? (size_t)(split - path + 1) : wcslen(path);
}

static wchar_t* absolute_path(const wchar_t* path) {
  DWORD size = GetFullPathNameW(path, 0, 0, 0);
  if (!size) return 0;
  wchar_t* full = malloc(size * sizeof *full);
  if (!full) fault("out of memory");
  DWORD used = GetFullPathNameW(path, size, full, 0);
  if (!used || used >= size) {
    DWORD why = GetLastError();
    free(full);
    SetLastError(why);
    return 0;
  }
  if (used > root_size(full) && full[used - 1] == L'\\') full[used - 1] = 0;
  return full;
}

static int climb(wchar_t* path) {
  size_t root = root_size(path);
  if (wcslen(path) <= root) return 0;
  wchar_t* last = wcsrchr(path, L'\\');
  path[last - path < (ptrdiff_t)root ? root : (size_t)(last - path)] = 0;
  return 1;
}

static wchar_t* join_windows_path(const wchar_t* folder, const wchar_t* name) {
  size_t size = wcslen(folder);
  wchar_t* path = malloc((size + wcslen(name) + 2) * sizeof *path);
  if (!path) fault("out of memory");
  wcscpy(path, folder);
  if (size && folder[size - 1] != L'\\' && folder[size - 1] != L'/') path[size++] = L'\\';
  wcscpy(path + size, name);
  wchar_t* longer = long_form(path);
  if (!longer) return path;
  free(path);
  return longer;
}

static wchar_t* for_open(const wchar_t* path) {
  wchar_t* full = absolute_path(path);
  if (!full) return 0;
  wchar_t* longer = long_form(full);
  if (!longer) return full;
  free(full);
  return longer;
}

static int is_there(const wchar_t* name) {
  wchar_t* path = for_open(name);
  DWORD attributes = path ? GetFileAttributesW(path) : INVALID_FILE_ATTRIBUTES;
  free(path);
  return attributes != INVALID_FILE_ATTRIBUTES;
}

static int is_folder(const wchar_t* name) {
  wchar_t* path = for_open(name);
  DWORD attributes = path ? GetFileAttributesW(path) : INVALID_FILE_ATTRIBUTES;
  free(path);
  return attributes != INVALID_FILE_ATTRIBUTES && attributes & FILE_ATTRIBUTE_DIRECTORY;
}

static int make_folders(wchar_t* path) {
  if (wcslen(path) < root_size(path)) return 0;
  for (wchar_t* end = path + root_size(path); (end = wcschr(end, L'\\')); end++) {
    *end = 0;
    int failed = !CreateDirectoryW(path, 0) && GetLastError() != ERROR_ALREADY_EXISTS;
    *end = L'\\';
    if (failed) return -1;
  }
  return 0;
}

static wchar_t* lock_path(wchar_t* path) { return for_open(path); }

static HANDLE open_path(const wchar_t* path, DWORD access, DWORD share, DWORD mode) {
  return CreateFileW(path, access, share, 0, mode, FILE_ATTRIBUTE_NORMAL, 0);
}

static int close_file(HANDLE file, int failed) {
  DWORD why = GetLastError();
  if (!CloseHandle(file) && !failed) return -1;
  if (failed) SetLastError(why);
  return failed ? -1 : 0;
}

static int at_file(HANDLE file, int64_t offset) {
  LARGE_INTEGER where;
  where.QuadPart = offset;
  return SetFilePointerEx(file, where, 0, FILE_BEGIN) != 0;
}

static int write_all(HANDLE file, const unsigned char* bytes, size_t size) {
  while (size) {
    DWORD taken;
    if (!WriteFile(file, bytes, size > 1 << 20 ? 1 << 20 : (DWORD)size, &taken, 0) || !taken) return -1;
    bytes += taken;
    size -= taken;
  }
  return 0;
}

static int64_t finished(HANDLE file) {
  unsigned char part[4096];
  LARGE_INTEGER length;
  if (!GetFileSizeEx(file, &length)) return -1;
  for (int64_t end = length.QuadPart; end > 0;) {
    DWORD count = end < (int64_t)sizeof part ? (DWORD)end : sizeof part, got;
    if (!at_file(file, end - count) || !ReadFile(file, part, count, &got, 0) || got != count) return -1;
    for (DWORD index = count; index-- > 0;)
      if (part[index] == '\n') return end - count + index + 1;
    end -= count;
  }
  return 0;
}

static int append_to(wchar_t* name, const unsigned char* line, size_t size) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  HANDLE file = make_folders(path) ? INVALID_HANDLE_VALUE :
    open_path(path, GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ, OPEN_ALWAYS);
  DWORD why = GetLastError();
  free(path);
  if (file == INVALID_HANDLE_VALUE) return SetLastError(why), -1;
  int64_t end = finished(file);
  return close_file(file, end < 0 || !at_file(file, end) || !SetEndOfFile(file) ||
                    write_all(file, line, size) || !FlushFileBuffers(file));
}

static int bytes_of_file(wchar_t* name, unsigned char** bytes, size_t* size) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  HANDLE file = open_path(path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, OPEN_EXISTING);
  DWORD why = GetLastError();
  free(path);
  if (file == INVALID_HANDLE_VALUE) return SetLastError(why), is_missing(why) ? 0 : -1;
  size_t room = 1 << 16;
  *bytes = malloc(room);
  *size = 0;
  for (;;) {
    if (!*bytes) fault("out of memory");
    DWORD taken, available = room - *size > 1 << 20 ? 1 << 20 : room - *size;
    if (!ReadFile(file, *bytes + *size, available, &taken, 0)) {
      close_file(file, 1);
      why = GetLastError();
      free(*bytes);
      return SetLastError(why), -1;
    }
    if (!taken) {
      CloseHandle(file);
      return 1;
    }
    *size += taken;
    if (*size == room) *bytes = realloc(*bytes, room *= 2);
  }
}

static int replace_with(wchar_t* name, const unsigned char* bytes, size_t size) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  if (make_folders(path)) {
    DWORD why = GetLastError();
    free(path);
    return SetLastError(why), -1;
  }
  size_t room = wcslen(path) + 44;
  wchar_t* other = malloc(room * sizeof *other);
  if (!other) fault("out of memory");
  static unsigned sequence;
  HANDLE file;
  do {
    swprintf(other, room, L"%ls.%lu.%u.new", path, (unsigned long)GetCurrentProcessId(), ++sequence);
    file = open_path(other, GENERIC_WRITE, 0, CREATE_NEW);
  } while (file == INVALID_HANDLE_VALUE && GetLastError() == ERROR_FILE_EXISTS);
  int failed = file == INVALID_HANDLE_VALUE;
  if (!failed) failed = close_file(file, write_all(file, bytes, size) || !FlushFileBuffers(file));
  if (!failed) failed = !MoveFileExW(other, path, MOVEFILE_REPLACE_EXISTING | MOVEFILE_WRITE_THROUGH);
  DWORD why = GetLastError();
  if (failed && file != INVALID_HANDLE_VALUE) DeleteFileW(other);
  free(other);
  free(path);
  SetLastError(why);
  return failed ? -1 : 0;
}

static int remove_file(wchar_t* name) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  int removed = DeleteFileW(path);
  DWORD why = GetLastError();
  free(path);
  SetLastError(why);
  return removed || is_missing(why) ? 0 : -1;
}

static int write_over(wchar_t* name, const unsigned char* bytes, size_t size) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  HANDLE file = open_path(path, GENERIC_WRITE, 0, CREATE_ALWAYS);
  DWORD why = GetLastError();
  free(path);
  if (file == INVALID_HANDLE_VALUE) return SetLastError(why), -1;
  return close_file(file, write_all(file, bytes, size));
}

static int facts_of(wchar_t* name, Facts* facts) {
  wchar_t* path = for_open(name);
  WIN32_FILE_ATTRIBUTE_DATA info;
  int is_found = path && GetFileAttributesExW(path, GetFileExInfoStandard, &info);
  DWORD why = GetLastError();
  free(path);
  if (!is_found) return SetLastError(why), -1;
  facts->length = (V)info.nFileSizeHigh << 32 | info.nFileSizeLow;
  // Windows counts tenths of a microsecond since 1601.
  V ticks = (V)info.ftLastWriteTime.dwHighDateTime << 32 | info.ftLastWriteTime.dwLowDateTime;
  facts->written = ticks / 10000 - 11644473600000;
  return 0;
}

static int move_to(wchar_t* from, wchar_t* to, int overwrites) {
  wchar_t *source = for_open(from), *target = for_open(to);
  int is_done = source && target &&
    MoveFileExW(source, target, MOVEFILE_COPY_ALLOWED | (overwrites ? MOVEFILE_REPLACE_EXISTING : 0));
  DWORD why = GetLastError();
  free(source);
  free(target);
  return SetLastError(why), is_done ? 0 : -1;
}

static int make_folder(wchar_t* name) {
  wchar_t* path = for_open(name);
  if (!path) return -1;
  size_t size = wcslen(path);
  wchar_t* whole = malloc((size + 2) * sizeof *whole);
  if (!whole) fault("out of memory");
  wcscpy(whole, path);
  if (whole[size - 1] != L'\\') wcscpy(whole + size, L"\\");
  int result = make_folders(whole);
  DWORD why = GetLastError();
  free(whole);
  free(path);
  return SetLastError(why), result;
}

static V names_now(V* given) {
  wchar_t* name = path_of(given[0]);
  wchar_t* path = join_windows_path(name, L"*");
  WIN32_FIND_DATAW entry;
  HANDLE scan = FindFirstFileW(path, &entry);
  DWORD why = GetLastError();
  free(path);
  free(name);
  if (scan == INVALID_HANDLE_VALUE) {
    if (is_missing(why)) return succeed(0, copy_texts);
    SetLastError(why);
    return system_problem();
  }
  V found = 0;
  do {
    if (entry.cFileName[0] != L'.' && !(entry.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY))
      found = cons(path_text(entry.cFileName), found);
  } while (FindNextFileW(scan, &entry));
  why = GetLastError();
  FindClose(scan);
  if (why != ERROR_NO_MORE_FILES) {
    SetLastError(why);
    return system_problem();
  }
  return succeed(sort_by((V)itself, found, text_compare), copy_texts);
}

static void release_file(V handle) { CloseHandle((HANDLE)handle); }

static int try_file_lock(wchar_t* path, V* handle) {
  wchar_t* longer = long_form(path);
  HANDLE file = open_path(longer ? longer : path, GENERIC_READ | GENERIC_WRITE, 0, OPEN_ALWAYS);
  DWORD why = GetLastError();
  free(longer);
  if (file != INVALID_HANDLE_VALUE) {
    *handle = (V)file;
    return 1;
  }
  SetLastError(why);
  return why == ERROR_SHARING_VIOLATION ? 0 : -1;
}

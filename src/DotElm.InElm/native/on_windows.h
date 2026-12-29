// What Windows has in another way than Linux, for the compiler. Programs of others need more, such as files and
// connections, and cannot be made for Windows through C.
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#include <fcntl.h>
#include <io.h>
#include <psapi.h>
#include <shellapi.h>
#include <wchar.h>

#define putc_unlocked putc

typedef SRWLOCK pthread_mutex_t;
typedef CONDITION_VARIABLE pthread_cond_t;
#define PTHREAD_MUTEX_INITIALIZER SRWLOCK_INIT
#define PTHREAD_COND_INITIALIZER CONDITION_VARIABLE_INIT
#define pthread_mutex_lock AcquireSRWLockExclusive
#define pthread_mutex_unlock ReleaseSRWLockExclusive
#define pthread_cond_wait(condition, lock) SleepConditionVariableSRW(condition, lock, INFINITE, 0)
#define pthread_cond_signal WakeConditionVariable
#define pthread_cond_broadcast WakeAllConditionVariable

static ssize_t getline(char** line, size_t* room, FILE* from) {
  size_t size = 0;
  int next;
  do {
    if (size + 2 > *room) {
      char* more = realloc(*line, *room = *room * 2 + 256);
      if (!more) return -1;
      *line = more;
    }
    if ((next = getc(from)) == EOF) break;
    (*line)[size++] = next;
  } while (next != '\n');
  if (!size) return -1;
  (*line)[size] = 0;
  return size;
}

// Paths and words are UTF-8 in the compiler, and UTF-16 there.
static wchar_t* wide(const char* text) {
  int size = MultiByteToWideChar(CP_UTF8, 0, text, -1, 0, 0);
  wchar_t* made = malloc(size * sizeof *made);
  if (made) MultiByteToWideChar(CP_UTF8, 0, text, -1, made, size);
  return made;
}

// Windows takes a path of 260 letters or more only when it is whole and begins with \\?\, or with \\?\UNC\ when the
// folder is of another computer.
static wchar_t* long_form(const wchar_t* path) {
  DWORD size = GetFullPathNameW(path, 0, 0, 0);
  if (size < 260 || !wcsncmp(path, L"\\\\?\\", 4)) return 0;
  wchar_t* made = malloc((size + 8) * sizeof *made);
  if (!made) return 0;
  wchar_t* rest = made + 8;
  if (!GetFullPathNameW(path, size, rest, 0)) return free(made), (wchar_t*)0;
  int is_shared = !wcsncmp(rest, L"\\\\", 2);
  wchar_t* start = is_shared ? L"\\\\?\\UNC" : L"\\\\?\\";
  wmemcpy(made, start, wcslen(start));
  if (is_shared) rest++;
  wmemmove(made + wcslen(start), rest, wcslen(rest) + 1);
  return made;
}

static FILE* file_to_read(const char* path) {
  wchar_t* name = wide(path);
  wchar_t* long_name = name ? long_form(name) : 0;
  FILE* file = name ? _wfopen(long_name ? long_name : name, L"rb") : 0;
  free(long_name);
  free(name);
  return file;
}

// Windows gives a program at most 32,767 characters, and the compiler is told of hundreds of files. So one word can be
// `@` and the path of a file with a word on each line.
static char** own_words(int* count) {
  _setmode(_fileno(stdin), _O_BINARY);
  _setmode(_fileno(stdout), _O_BINARY);
  _setmode(_fileno(stderr), _O_BINARY);
  int given = 0, made = 0, room = 0;
  wchar_t** words = CommandLineToArgvW(GetCommandLineW(), &given);
  char** all = 0;
  for (int i = 0; i < given; i++) {
    int size = WideCharToMultiByte(CP_UTF8, 0, words[i], -1, 0, 0, 0, 0);
    char* word = malloc(size);
    WideCharToMultiByte(CP_UTF8, 0, words[i], -1, word, size, 0, 0);
    FILE* list = i && word[0] == '@' ? file_to_read(word + 1) : 0;
    do {
      if (list) {
        size_t wanted = 0;
        word = 0;
        ssize_t read = getline(&word, &wanted, list);
        if (read < 0) break;
        if (word[read - 1] == '\n') word[read - 1] = 0;
      }
      if (made + 1 >= room) all = realloc(all, (room = room * 2 + 64) * sizeof *all);
      all[made++] = word;
    } while (list);
    if (list) fclose(list);
  }
  all[made] = 0;
  *count = made;
  return all;
}

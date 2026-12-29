// A program that other programs start in tests. Its first word says what it does.
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef _WIN32
#include <windows.h>
#include <direct.h>
#include <fcntl.h>
#include <io.h>
#include <shellapi.h>
static void wait(int milliseconds) { Sleep(milliseconds); }
#else
#include <signal.h>
#include <spawn.h>
#include <unistd.h>
extern char** environ;
static void wait(int milliseconds) { usleep(milliseconds * 1000); }
#endif

static int count;
static char** words;

#ifdef _WIN32
static char* utf8(const wchar_t* from) {
  int size = WideCharToMultiByte(CP_UTF8, 0, from, -1, 0, 0, 0, 0);
  char* made = malloc(size);
  WideCharToMultiByte(CP_UTF8, 0, from, -1, made, size, 0, 0);
  return made;
}

static void start_self(void) {
  wchar_t path[1000], line[2000] = L"helper";
  GetModuleFileNameW(0, path, 1000);
  wchar_t** own = CommandLineToArgvW(GetCommandLineW(), &count);
  for (int i = 2; i < count; i++) wcscat(wcscat(wcscat(line, L" \""), own[i]), L"\"");
  STARTUPINFOW how = { .cb = sizeof how, .dwFlags = STARTF_USESTDHANDLES, .hStdInput = GetStdHandle(STD_INPUT_HANDLE),
    .hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE), .hStdError = GetStdHandle(STD_ERROR_HANDLE) };
  PROCESS_INFORMATION made;
  if (!CreateProcessW(path, line, 0, 0, TRUE, 0, 0, 0, &how, &made)) exit(9);
}

static void show_variable(const wchar_t* name) {
  wchar_t value[1000];
  SetLastError(0);
  DWORD size = GetEnvironmentVariableW(name, value, 1000);
  printf("%s\n", !size && GetLastError() == ERROR_ENVVAR_NOT_FOUND ? "not set" : utf8(size ? value : L""));
}
#else
static void start_self(void) {
  pid_t made;
  char** rest = words + 1;
  char* first = rest[0];
  rest[0] = "helper";
  if (posix_spawn(&made, "/proc/self/exe", 0, 0, rest, environ)) exit(9);
  rest[0] = first;
}
#endif

int main(int given, char** own) {
  count = given;
  words = own;
#ifdef _WIN32
  _setmode(0, _O_BINARY);
  _setmode(1, _O_BINARY);
  _setmode(2, _O_BINARY);
  wchar_t** wide = CommandLineToArgvW(GetCommandLineW(), &count);
  words = calloc(count + 1, sizeof *words);
  for (int i = 0; i < count; i++) words[i] = utf8(wide[i]);
#endif
  const char* what = count > 1 ? words[1] : "";
  if (!strcmp(what, "words"))
    for (int i = 2; i < count; i++) printf("[%s]", words[i]);
  if (!strcmp(what, "variables"))
    for (int i = 2; i < count; i++) {
#ifdef _WIN32
      show_variable(wide[i]);
#else
      printf("%s\n", getenv(words[i]) ? getenv(words[i]) : "not set");
#endif
    }
  // The last part of the folder it works in.
  if (!strcmp(what, "folder")) {
    char here[4000];
    if (!getcwd(here, sizeof here)) return 9;
    char *slash = strrchr(here, '/'), *other = strrchr(here, '\\');
    fputs((slash > other ? slash : other) + 1, stdout);
  }
  if (!strcmp(what, "repeat")) {
    char part[4096];
    for (size_t size; (size = fread(part, 1, sizeof part, stdin));) fwrite(part, 1, size, stdout);
  }
  // Both at once, more than a pipe holds.
  if (!strcmp(what, "flood"))
    for (int i = 0; i < atoi(words[2]); i++) {
      fprintf(stdout, "out %07d\n", i);
      fprintf(stderr, "err %07d\n", i);
    }
  if (!strcmp(what, "exit")) {
    fputs(words[3], stderr);
    return atoi(words[2]);
  }
  if (!strcmp(what, "raw")) fwrite("a\377\0b\303", 1, 5, stdout);
  if (!strcmp(what, "sleep")) wait(atoi(words[2]));
  // Leaves a file behind, unless it is stopped before.
  if (!strcmp(what, "later")) {
    wait(atoi(words[2]));
    fclose(fopen(words[3], "w"));
  }
  // The rest are the words of another one that it starts, and leaves or waits for.
  if (!strcmp(what, "leave")) start_self();
  if (!strcmp(what, "with")) {
    start_self();
    wait(5000);
  }
#ifndef _WIN32
  if (!strcmp(what, "signal")) raise(atoi(words[2]));
#endif
  return 0;
}

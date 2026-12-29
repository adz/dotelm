// A row of words that grows.
typedef struct { wchar_t* d; size_t n, room; } Wide;

static void add_wide(Wide* to, const wchar_t* from, size_t count) {
  if (to->n + count + 1 > to->room) {
    to->room = (to->n + count + 1) * 2;
    to->d = realloc(to->d, to->room * sizeof *to->d);
    if (!to->d) fault("out of memory");
  }
  wmemcpy(to->d + to->n, from, count);
  to->n += count;
  to->d[to->n] = 0;
}

static void add_words(Wide* to, const wchar_t* from) { add_wide(to, from, wcslen(from)); }

static int has_ending(const wchar_t* path, const wchar_t* ending) {
  size_t size = wcslen(path), wanted = wcslen(ending);
  return size > wanted && !_wcsicmp(path + size - wanted, ending);
}

static int is_script(const wchar_t* path) { return has_ending(path, L".cmd") || has_ending(path, L".bat"); }
static int is_program(const wchar_t* path) { return has_ending(path, L".exe") || has_ending(path, L".com"); }

static int is_file(const wchar_t* path) { return is_there(path) && !is_folder(path); }

// The file that this name means when it has one of the endings that Windows is told to try, or 0.
static wchar_t* with_ending(const wchar_t* start) {
  if ((is_script(start) || is_program(start)) && is_file(start)) return absolute_path(start);
  static wchar_t endings[4096];
  DWORD size = GetEnvironmentVariableW(L"PATHEXT", endings, 4096);
  const wchar_t* at = size && size < 4096 ? endings : L".COM;.EXE;.BAT;.CMD";
  while (*at) {
    size_t count = wcscspn(at, L";");
    Wide path = { 0 };
    add_words(&path, start);
    add_wide(&path, at, count);
    wchar_t* whole = count && (is_script(path.d) || is_program(path.d)) && is_file(path.d) ? absolute_path(path.d) : 0;
    free(path.d);
    if (whole) return whole;
    at += count;
    at += *at == L';';
  }
  return 0;
}

static wchar_t* on_path(const wchar_t* name) {
  DWORD size = GetEnvironmentVariableW(L"PATH", 0, 0);
  wchar_t *folders = calloc(size + 1, sizeof *folders), *found = 0;
  if (!folders) fault("out of memory");
  if (size) GetEnvironmentVariableW(L"PATH", folders, size);
  for (wchar_t *at = folders, *end; *at && !found; at = end) {
    end = at + wcscspn(at, L";");
    wchar_t* last = end;
    if (*end) end++;
    while (at < last && *at == L'"') at++;
    while (at < last && last[-1] == L'"') last--;
    if (at == last) continue;
    Wide path = { 0 };
    add_wide(&path, at, last - at);
    add_words(&path, L"\\");
    add_words(&path, name);
    found = with_ending(path.d);
    free(path.d);
  }
  free(folders);
  return found;
}

// As .NET writes them, and as the C library of most programs reads them.
static void add_argument(Wide* line, const wchar_t* word) {
  if (line->n) add_words(line, L" ");
  if (*word && !wcspbrk(word, L" \t\n\v\"")) return add_words(line, word);
  add_words(line, L"\"");
  for (;;) {
    size_t slashes = wcsspn(word, L"\\");
    word += slashes;
    // Before a quote each one is written twice, as it would hide the quote.
    size_t times = *word && *word != L'"' ? slashes : slashes * 2;
    while (times--) add_words(line, L"\\");
    if (!*word) break;
    if (*word == L'"') add_words(line, L"\\");
    add_wide(line, word++, 1);
  }
  add_words(line, L"\"");
}

// Some of Windows' own variables begin with `=`.
static size_t name_size(const wchar_t* variable) { return *variable ? 1 + wcscspn(variable + 1, L"=") : 0; }

static int in_name_order(const void* one, const void* other) {
  const wchar_t *a = *(const wchar_t* const*)one, *b = *(const wchar_t* const*)other;
  size_t first = name_size(a), second = name_size(b);
  int order = _wcsnicmp(a, b, first < second ? first : second);
  return order ? order : (first > second) - (first < second);
}

// The caller's variables with the changes, each ended by a 0 and all of them by another. `changes` has `NAME=value`, or
// `NAME` for one that goes.
static wchar_t* variables_with(V changes) {
  wchar_t *own = GetEnvironmentStringsW(), **all;
  size_t made = 0, room = list_length(changes);
  for (wchar_t* at = own; *at; at += wcslen(at) + 1) room++;
  V count = list_length(changes);
  wchar_t** changed = calloc(count + 1, sizeof *changed);
  all = calloc(room + 1, sizeof *all);
  if (!changed || !all) fault("out of memory");
  for (V i = 0; i < count; i++, changes = P(changes)[1]) changed[i] = path_of(P(changes)[0]);
  for (wchar_t* at = own; *at; at += wcslen(at) + 1) {
    int is_changed = 0;
    for (V i = 0; i < count && !is_changed; i++) is_changed = !in_name_order(&changed[i], &at);
    if (!is_changed) all[made++] = at;
  }
  for (V i = 0; i < count; i++)
    if (changed[i][name_size(changed[i])]) all[made++] = changed[i];
  qsort(all, made, sizeof *all, in_name_order);
  Wide block = { 0 };
  for (size_t i = 0; i < made; i++) add_wide(&block, all[i], wcslen(all[i]) + 1);
  add_wide(&block, L"\0", 2);
  for (V i = 0; i < count; i++) free(changed[i]);
  free(changed);
  free(all);
  FreeEnvironmentStringsW(own);
  return block.d;
}

typedef struct { HANDLE pipe; Said* said; HANDLE too_much; int is_over; } Reading;
typedef struct { HANDLE pipe; const B* input; } Writing;

static DWORD WINAPI read_output(void* given) {
  Reading* reading = given;
  static __thread unsigned char bytes[1 << 16];
  DWORD count;
  while (ReadFile(reading->pipe, bytes, sizeof bytes, &count, 0))
    if (!take(reading->said, bytes, count)) {
      reading->is_over = 1;
      SetEvent(reading->too_much);
      break;
    }
  return 0;
}

// A program may end its input before it has read all, which is no failure.
static DWORD WINAPI write_input(void* given) {
  Writing* writing = given;
  DWORD count;
  for (V at = 0; at < writing->input->n; at += count) {
    V left = writing->input->n - at;
    if (!WriteFile(writing->pipe, writing->input->d + at, left < 1 << 16 ? (DWORD)left : 1 << 16, &count, 0)) break;
  }
  CloseHandle(writing->pipe);
  return 0;
}

// Something that the program started may still hold a pipe, and then the thread waits for it.
static void end_thread(HANDLE thread) {
  while (WaitForSingleObject(thread, 5) == WAIT_TIMEOUT) CancelSynchronousIo(thread);
  CloseHandle(thread);
}

typedef struct { HANDLE program, job, input, output, errors; } Child;

static int make_pipe(HANDLE* ours, HANDLE* theirs, int they_read) {
  SECURITY_ATTRIBUTES shared = { sizeof shared, 0, TRUE };
  if (!(they_read ? CreatePipe(theirs, ours, &shared, 0) : CreatePipe(ours, theirs, &shared, 0))) return 0;
  return SetHandleInformation(*ours, HANDLE_FLAG_INHERIT, 0);
}

// When the job closes, all in it ends, also when this program is stopped. Windows 7 has no job within another, so there
// the program may be without one.
static HANDLE job_of(HANDLE program) {
  HANDLE job = CreateJobObjectW(0, 0);
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits = { 0 };
  limits.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
  if (job && SetInformationJobObject(job, JobObjectExtendedLimitInformation, &limits, sizeof limits)
      && AssignProcessToJobObject(job, program))
    return job;
  if (job) CloseHandle(job);
  return 0;
}

// What the program leaves running goes on after it, as on Linux.
static void release_job(HANDLE job) {
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION none = { 0 };
  SetInformationJobObject(job, JobObjectExtendedLimitInformation, &none, sizeof none);
  CloseHandle(job);
}

// A program as it was asked for, with what Windows wants to have of it. `problem` says why it can't be started.
typedef struct { wchar_t *path, *folder, *line, *variables; V problem; } Wanted;

static Wanted wanted_of(V program, V folder, V changes) {
  Wanted wanted = { 0 };
  wchar_t* name = path_of(P(program)[0]);
  int is_path = !!wcspbrk(name, L"/\\:");
  wanted.path = is_path ? with_ending(name) : on_path(name);
  free(name);
  if (!wanted.path) wanted.problem = not_started(text_of_c(is_path ? no_program : not_on_path));
  else if (is_script(wanted.path))
    wanted.problem =
      not_started(append(text_of_wide(wanted.path), text_of_c(" is a script. Name the program that it starts.")));
  if (wanted.problem) return wanted;
  if (folder != NOTHING) {
    wchar_t* given = path_of(P(folder)[1]);
    if (is_folder(given)) wanted.folder = absolute_path(given);
    free(given);
    if (!wanted.folder) wanted.problem = no_folder(P(folder)[1]);
  }
  Wide line = { 0 };
  add_words(&line, L"\"");
  add_words(&line, wanted.path);
  add_words(&line, L"\"");
  for (V rest = P(program)[1]; rest; rest = P(rest)[1]) {
    wchar_t* word = path_of(P(rest)[0]);
    add_argument(&line, word);
    free(word);
  }
  wanted.line = line.d;
  wanted.variables = variables_with(changes);
  return wanted;
}

static void forget(Wanted* wanted) {
  free(wanted->path);
  free(wanted->folder);
  free(wanted->line);
  free(wanted->variables);
}

// Starts it with three handles as its input, output and errors, and closes those. Of all handles that can be passed on,
// the program gets only these. Gives 0, or the number of what went wrong.
static DWORD spawn(const Wanted* wanted, HANDLE theirs[3], int is_apart, HANDLE* program, HANDLE* job) {
  STARTUPINFOEXW how = { 0 };
  SIZE_T size = 0;
  InitializeProcThreadAttributeList(0, 1, 0, &size);
  how.lpAttributeList = malloc(size);
  if (!how.lpAttributeList) fault("out of memory");
  how.StartupInfo.cb = sizeof how;
  how.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
  how.StartupInfo.hStdInput = theirs[0];
  how.StartupInfo.hStdOutput = theirs[1];
  how.StartupInfo.hStdError = theirs[2];
  PROCESS_INFORMATION made = { 0 };
  int has_list = InitializeProcThreadAttributeList(how.lpAttributeList, 1, 0, &size);
  int is_started = has_list
    && UpdateProcThreadAttribute(how.lpAttributeList, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, theirs,
                                 3 * sizeof *theirs, 0, 0)
    && CreateProcessW(wanted->path, wanted->line, 0, 0, TRUE,
                      CREATE_SUSPENDED | CREATE_NO_WINDOW | CREATE_UNICODE_ENVIRONMENT | EXTENDED_STARTUPINFO_PRESENT,
                      wanted->variables, wanted->folder, &how.StartupInfo, &made);
  DWORD why = is_started ? 0 : GetLastError();
  if (has_list) DeleteProcThreadAttributeList(how.lpAttributeList);
  free(how.lpAttributeList);
  for (int i = 0; i < 3; i++) CloseHandle(theirs[i]);
  if (!is_started) return why ? why : ERROR_GEN_FAILURE;
  *program = made.hProcess;
  *job = is_apart ? 0 : job_of(made.hProcess);
  ResumeThread(made.hThread);
  CloseHandle(made.hThread);
  return 0;
}

// Gives 0, or the number of what went wrong.
static DWORD start_child(Child* child, const Wanted* wanted) {
  HANDLE theirs[3] = { 0 };
  if (make_pipe(&child->input, &theirs[0], 1) && make_pipe(&child->output, &theirs[1], 0)
      && make_pipe(&child->errors, &theirs[2], 0))
    return spawn(wanted, theirs, 0, &child->program, &child->job);
  DWORD why = GetLastError();
  for (int i = 0; i < 3; i++)
    if (theirs[i]) CloseHandle(theirs[i]);
  return why;
}

static HANDLE thread_for(LPTHREAD_START_ROUTINE work, void* given) {
  HANDLE made = CreateThread(0, 1 << 18, work, given, 0, 0);
  if (!made) fault("no thread for the output of a program");
  return made;
}

// Follows the program to its end and gives 0, or says which limit it broke.
static V follow(Child* child, ChildRun* run, const HANDLE* readers, const Reading* output, HANDLE too_much) {
  V started = passed_ms();
  HANDLE all[] = { too_much, child->program, readers[0], readers[1] };
  int count = 4, ended = 0;
  while (count > 1) {
    Deadline next = next_deadline(run, started, ended);
    if (next.limit && !next.left) return failure(next.limit, (V)&empty_text);
    DWORD wait = next.limit && next.left < 1000000 ? (DWORD)next.left : 1000000;
    DWORD which = WaitForMultipleObjects(count, all, FALSE, wait) - WAIT_OBJECT_0;
    if (which == 0) return failure("OutputTooLarge", text_of_c(output->is_over ? "stdout" : "stderr"));
    if (which >= (DWORD)count) continue;
    if (all[which] == child->program) ended = 1;
    all[which] = all[--count];
  }
  // It may have been the last thing that came.
  if (WaitForSingleObject(too_much, 0) == WAIT_OBJECT_0)
    return failure("OutputTooLarge", text_of_c(output->is_over ? "stdout" : "stderr"));
  return 0;
}

static V run_started(Child* child, ChildRun* run, const B* input) {
  HANDLE too_much = CreateEventW(0, TRUE, FALSE, 0);
  Reading output = { child->output, &run->output, too_much, 0 }, errors = { child->errors, &run->errors, too_much, 0 };
  Writing writing = { child->input, input };
  HANDLE writer = thread_for(write_input, &writing);
  HANDLE readers[] = { thread_for(read_output, &output), thread_for(read_output, &errors) };
  V answer = follow(child, run, readers, &output, too_much);
  if (answer && child->job) TerminateJobObject(child->job, 1);
  else if (answer) TerminateProcess(child->program, 1);
  end_thread(writer);
  end_thread(readers[0]);
  end_thread(readers[1]);
  WaitForSingleObject(child->program, INFINITE);
  DWORD code = 0;
  GetExitCodeProcess(child->program, &code);
  if (child->job) release_job(child->job);
  CloseHandle(child->program);
  CloseHandle(child->output);
  CloseHandle(child->errors);
  CloseHandle(too_much);
  return answer ? answer : ended_with(run, (int32_t)code);
}

static V run_child(ChildRun* run, V program, V folder, V variables, const B* input) {
  Wanted wanted = wanted_of(program, folder, variables);
  Child child = { 0 };
  V answer = wanted.problem;
  DWORD why = answer ? 0 : start_child(&child, &wanted);
  forget(&wanted);
  if (answer) return answer;
  if (!why) return run_started(&child, run, input);
  if (child.input) CloseHandle(child.input);
  if (child.output) CloseHandle(child.output);
  if (child.errors) CloseHandle(child.errors);
  SetLastError(why);
  return not_started(system_words());
}

// A file that the program gets. Without one its output goes nowhere.
static HANDLE file_for(V file, DWORD access, DWORD mode) {
  SECURITY_ATTRIBUTES shared = { sizeof shared, 0, TRUE };
  wchar_t *name = file == NOTHING ? 0 : path_of(P(file)[1]), *path = name ? for_open(name) : 0;
  HANDLE made = CreateFileW(name ? path : L"NUL", access, FILE_SHARE_READ | FILE_SHARE_WRITE, &shared,
                            name ? mode : OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  DWORD why = GetLastError();
  free(name);
  free(path);
  SetLastError(why);
  return made;
}

typedef struct { HANDLE program, job; } Beside;

static V start_beside(V program, V folder, V variables, V output, V errors, int is_apart, V* beside) {
  Wanted wanted = wanted_of(program, folder, variables);
  V answer = wanted.problem;
  if (!answer) {
    HANDLE files[3];
    DWORD why = 0;
    int opened = 0;
    for (; opened < 3 && !why; opened++) {
      V file = opened == 1 ? output : opened == 2 ? errors : NOTHING;
      files[opened] = file_for(file, opened ? GENERIC_WRITE : GENERIC_READ, CREATE_ALWAYS);
      if (files[opened] == INVALID_HANDLE_VALUE) why = GetLastError();
    }
    Beside made = { 0 };
    if (why)
      for (int i = 0; i < opened - 1; i++) CloseHandle(files[i]);
    else why = spawn(&wanted, files, is_apart, &made.program, &made.job);
    if (why) {
      SetLastError(why);
      answer = not_started(system_words());
    } else if (is_apart) CloseHandle(made.program);
    else {
      Beside* kept = malloc(sizeof *kept);
      if (!kept) fault("out of memory");
      *kept = made;
      *beside = (V)kept;
    }
  }
  forget(&wanted);
  return answer;
}

static void stop_beside(V beside) {
  Beside* kept = (Beside*)beside;
  if (kept->job) TerminateJobObject(kept->job, 1);
  else TerminateProcess(kept->program, 1);
  WaitForSingleObject(kept->program, INFINITE);
  if (kept->job) CloseHandle(kept->job);
  CloseHandle(kept->program);
  free(kept);
}

static V this_program_now(V* given) {
  static wchar_t path[1 << 15];
  DWORD size = GetModuleFileNameW(0, path, 1 << 15);
  if (!size || size == 1 << 15) return failure("IoFailed", system_words());
  return succeed(path_text(path), copy_text);
}

// How much memory is free for this program: what the computer has left, or less when it runs in a group with a limit of
// its own, as in a container. Beyond that limit the system ends a program without a word.

#ifdef _WIN32
static size_t free_memory(const char* system) {
  MEMORYSTATUSEX has = { .dwLength = sizeof has };
  GlobalMemoryStatusEx(&has);
  size_t least = has.ullAvailPhys < has.ullAvailPageFile ? has.ullAvailPhys : has.ullAvailPageFile;
  // A container is a job there.
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION job;
  if (QueryInformationJobObject(0, JobObjectExtendedLimitInformation, &job, sizeof job, 0) &&
      job.BasicLimitInformation.LimitFlags & JOB_OBJECT_LIMIT_JOB_MEMORY && job.JobMemoryLimit < least)
    least = job.JobMemoryLimit;
  return least;
}

static size_t used_memory(void) {
  PROCESS_MEMORY_COUNTERS_EX used = { .cb = sizeof used };
  K32GetProcessMemoryInfo(GetCurrentProcess(), (void*)&used, sizeof used);
  return used.PrivateUsage;
}
#else
// The number at the start of this file, or after `word` in it. None when the file is not there or says `max`.
static int number_in(const char* folder, const char* name, const char* word, size_t* found) {
  char path[4096], line[256];
  if (snprintf(path, sizeof path, "%s/%s", folder, name) >= (int)sizeof path) return 0;
  FILE* file = fopen(path, "r");
  if (!file) return 0;
  int is_there = 0;
  size_t length = strlen(word);
  while (!is_there && fgets(line, sizeof line, file))
    is_there = !strncmp(line, word, length) && sscanf(line + length, "%zu", found) == 1;
  fclose(file);
  return is_there;
}

// `system` is where the system tells about itself: nothing, or another folder in a test.
static size_t free_memory(const char* system) {
  size_t kilobytes = 0, least = SIZE_MAX;
  char folder[4096], line[4096];
  snprintf(folder, sizeof folder, "%s/proc", system);
  if (number_in(folder, "meminfo", "MemAvailable:", &kilobytes)) least = kilobytes * 1024;
  snprintf(folder, sizeof folder, "%s/proc/self/cgroup", system);
  FILE* told = fopen(folder, "r");
  // Version 2 of the groups has one line, `0::` and the path of the group. Older ones are not read.
  while (told && fgets(line, sizeof line, told)) {
    if (strncmp(line, "0::", 3)) continue;
    line[strcspn(line, "\n")] = 0;
    int size = snprintf(folder, sizeof folder, "%s/sys/fs/cgroup%s", system, line + 3);
    size_t root = strlen(system) + strlen("/sys/fs/cgroup");
    if (size >= (int)sizeof folder) break;
    // Each group above this one can have a limit too.
    for (;;) {
      size_t most, used, files = 0;
      if (number_in(folder, "memory.max", "", &most) && number_in(folder, "memory.current", "", &used)) {
        // What it read from files is given back when it is needed.
        number_in(folder, "memory.stat", "inactive_file ", &files);
        used = used > files ? used - files : 0;
        size_t left = most > used ? most - used : 0;
        if (left < least) least = left;
      }
      char* last = strrchr(folder, '/');
      if (!last || (size_t)(last - folder) < root) break;
      *last = 0;
    }
    break;
  }
  if (told) fclose(told);
  return least == SIZE_MAX ? (size_t)sysconf(_SC_PHYS_PAGES) * sysconf(_SC_PAGESIZE) : least;
}

// How much memory this program has now. The system's own number for the most that it had cannot be used: that starts with
// what the program that started this one had.
static size_t used_memory(void) {
#ifdef __APPLE__
  struct rusage used;
  getrusage(RUSAGE_SELF, &used);
  return used.ru_maxrss;
#else
  size_t all = 0, pages = 0;
  FILE* told = fopen("/proc/self/statm", "r");
  if (told && fscanf(told, "%zu %zu", &all, &pages) != 2) pages = 0;
  if (told) fclose(told);
  return pages * sysconf(_SC_PAGESIZE);
#endif
}
#endif

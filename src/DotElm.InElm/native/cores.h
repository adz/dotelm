// How many cores this program may use. Many have two threads, and the system counts each as a processor. The second one
// needs a work area too, but shares everything that calculates with the first and makes nothing measurably faster.

#ifdef _WIN32
static int cores(void) {
  // On a computer with more than 64 processors Windows starts a program in one group of those.
  ULONG_PTR allowed = 0, all = 0;
  DWORD size = 0;
  GetProcessAffinityMask(GetCurrentProcess(), &allowed, &all);
  GetLogicalProcessorInformationEx(RelationProcessorCore, 0, &size);
  char* told = malloc(size);
  int found = 0;
  if (told && GetLogicalProcessorInformationEx(RelationProcessorCore, (void*)told, &size))
    for (DWORD at = 0; at < size;) {
      SYSTEM_LOGICAL_PROCESSOR_INFORMATION_EX* one = (void*)(told + at);
      found += (one->Processor.GroupMask[0].Mask & allowed) != 0;
      at += one->Size;
    }
  free(told);
  return found ? found : 1;
}
#else
// Whether the system says that this processor shares its core with an earlier one that may be used too. `system` is
// where it tells about itself: nothing, or another folder in a test.
static int is_second(const char* system, int processor, const cpu_set_t* allowed) {
  char path[4096];
  const char* place = "%s/sys/devices/system/cpu/cpu%d/topology/thread_siblings_list";
  int size = snprintf(path, sizeof path, place, system, processor);
  FILE* told = size < (int)sizeof path ? fopen(path, "r") : 0;
  if (!told) return 0;
  // Such as `0,12` or `0-1`.
  int from, to, found = 0;
  while (!found && fscanf(told, "%d", &from) == 1) {
    int next = fgetc(told);
    to = from;
    if (next == '-') {
      if (fscanf(told, "%d", &to) != 1) break;
      next = fgetc(told);
    }
    for (int i = from; i <= to && i < processor; i++) found = found || CPU_ISSET(i, allowed);
    if (next != ',') break;
  }
  fclose(told);
  return found;
}

static int cores_in(const char* system, const cpu_set_t* allowed) {
  int cores = 0;
  for (int i = 0; i < CPU_SETSIZE; i++) cores += CPU_ISSET(i, allowed) && !is_second(system, i, allowed);
  return cores;
}

static int cores(void) {
  cpu_set_t allowed;
  return sched_getaffinity(0, sizeof allowed, &allowed) ? 1 : cores_in("", &allowed);
}
#endif

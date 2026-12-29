// AREAS
// An area is one row of addresses, so an address says by itself whether it is in there. Linux gives memory for the
// addresses that are used, when they are. Windows wants to be told before, and a program does that a step at a time.

// How many words a step has.
#define STEP ((size_t)1 << 19)

#ifdef _WIN32
static void* reserve(size_t size) {
  void* made = VirtualAlloc(0, size, MEM_RESERVE, PAGE_READWRITE);
  if (!made) fault("no room for a memory area");
  return made;
}

// How far a new area can be used, or one that memory was taken from.
static V* ready(V* from, V* end) { return from; }

// Makes it so for all up to `until`. What can be used already stays as it is.
static void get_ready(V* from, V* until) {
  if (!VirtualAlloc(from, (until - from) * 8, MEM_COMMIT, PAGE_READWRITE)) fault("out of memory");
}

static void give_memory_back(V* from, V* end) {
  size_t page = 4096, first = ((size_t)from + page - 1) & ~(page - 1);
  if (first < (size_t)end) VirtualFree((void*)first, (size_t)end - first, MEM_DECOMMIT);
}
#else

static void* reserve(size_t size) {
  void* made = mmap(0, size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  if (made == MAP_FAILED) fault("no room for a memory area");
  return made;
}

static V* ready(V* from, V* end) { return end; }
static void get_ready(V* from, V* until) {}
static void give_memory_back(V* from, V* end) { madvise(from, (end - from) * 8, MADV_DONTNEED); }
#endif

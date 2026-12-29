// RUNNING OUT OF STACK
// Calls that go too deep reach the page after the stack, which nobody may use. The system tells so, and no call has to
// check for room.

static __attribute__((noreturn)) void too_deep(const char* place) {
  fault_at(place, "F007", "calls that end",
           "calls nested beyond the limit. "
           "Check that the recursion stops, or make the recursive call the last thing the function does.");
}

#ifdef _WIN32
// Windows tells with an exception, for which hardly any stack may be left. So another thread waits from the start and says
// it. A program there has no list of its names that could be read, so this cannot tell where.
static HANDLE is_full;
// The item that the thread was at. Of several threads the first item counts, as with any other fault.
static _Atomic V full_at = INT64_MAX;

static DWORD WINAPI tell_full(void* unused) {
  WaitForSingleObject(is_full, INFINITE);
  for (int i = 0; i < threads; i++)
    while (atomic_load(&places[i]) < atomic_load(&full_at)) usleep(20);
  too_deep(0);
}

static LONG CALLBACK ran_out(EXCEPTION_POINTERS* what) {
  if (what->ExceptionRecord->ExceptionCode != EXCEPTION_STACK_OVERFLOW) return EXCEPTION_CONTINUE_SEARCH;
  for (V before = atomic_load(&full_at); place < before;)
    if (atomic_compare_exchange_weak(&full_at, &before, place)) break;
  SetEvent(is_full);
  Sleep(INFINITE);
  return EXCEPTION_CONTINUE_SEARCH;
}

static void watch_stack(void) {
  static atomic_int is_watched;
  ULONG room = 1 << 16;
  SetThreadStackGuarantee(&room);
  // Some C compilers make a variable of a thread when it is first used, and `ran_out` has no room for that.
  *(volatile V*)&place;
  if (atomic_exchange(&is_watched, 1)) return;
  is_full = CreateEventA(0, 0, 0, 0);
  CloseHandle(CreateThread(0, 1 << 16, tell_full, 0, 0, 0));
  AddVectoredExceptionHandler(1, ran_out);
}
#else
#include <elf.h>
#include <fcntl.h>
#include <link.h>
#include <signal.h>
#include <sys/stat.h>
#include <ucontext.h>

// Linux tells with a signal. What went wrong is then found in what is still there: the return addresses on the stack, the
// names in the file of the program, and the list that `Native.elm` writes of functions that can get to themselves.

// Lines with the name in C, a tab, and the place.
static const char* circular_functions(void);

static __thread char* stack_end; // The lowest address.
#define NEAR_THE_END ((size_t)1 << 20)
#define MOST_NAMES 64

#ifdef __FTLC__
// Its headers lack these, which the format of the file fixes. Its programs are never moved from where the file says, and
// have their names only with `-g`.
typedef struct {
  char magic[16];
  uint16_t e_type, e_machine;
  uint32_t e_version;
  uint64_t e_entry, e_phoff, e_shoff;
  uint32_t e_flags;
  uint16_t e_ehsize, e_phentsize, e_phnum, e_shentsize, e_shnum, e_shstrndx;
} Elf64_Ehdr;
typedef struct {
  uint32_t sh_name, sh_type;
  uint64_t sh_flags, sh_addr, sh_offset, sh_size;
  uint32_t sh_link, sh_info;
  uint64_t sh_addralign, sh_entsize;
} Elf64_Shdr;
typedef struct {
  uint32_t st_name;
  unsigned char st_info, st_other;
  uint16_t st_shndx;
  uint64_t st_value, st_size;
} Elf64_Sym;
#define ELF64_ST_TYPE(info) ((info) & 15)
#define SHT_SYMTAB 2
#define STT_FUNC 2
#endif

typedef struct { const ElfW(Sym)* symbols; size_t count; const char* names; uintptr_t moved; } Symbols;

#ifndef __FTLC__
static int first_moved(struct dl_phdr_info* info, size_t size, void* moved) {
  *(uintptr_t*)moved = info->dlpi_addr;
  return 1;
}
#endif

// A program without its names, after `strip`, has none.
static Symbols own_symbols(void) {
  Symbols found = { 0 };
  int file = open("/proc/self/exe", O_RDONLY);
  struct stat about;
  if (file < 0 || fstat(file, &about)) return found;
  const char* all = mmap(0, about.st_size, PROT_READ, MAP_PRIVATE, file, 0);
  if (all == MAP_FAILED) return found;
  const ElfW(Ehdr)* head = (const void*)all;
  const ElfW(Shdr)* parts = (const void*)(all + head->e_shoff);
  for (int i = 0; i < head->e_shnum; i++) {
    if (parts[i].sh_type != SHT_SYMTAB) continue;
    found.symbols = (const void*)(all + parts[i].sh_offset);
    found.count = parts[i].sh_size / sizeof(ElfW(Sym));
    found.names = all + parts[parts[i].sh_link].sh_offset;
  }
#ifndef __FTLC__
  dl_iterate_phdr(first_moved, &found.moved);
#endif
  return found;
}

// The place of the function that this address is in, if it can get to itself. The C compiler may add to a name, such as
// `.part.0`.
static const char* circular_at(const Symbols* own, uintptr_t address) {
  for (size_t i = 0; i < own->count; i++) {
    const ElfW(Sym)* one = own->symbols + i;
    if (ELF64_ST_TYPE(one->st_info) != STT_FUNC || address - own->moved - one->st_value >= one->st_size) continue;
    const char* name = own->names + one->st_name;
    size_t size = strcspn(name, ".");
    for (const char* at = circular_functions(); *at; at = strchr(at, '\n') + 1)
      if (!strncmp(at, name, size) && at[size] == '\t') return at + size + 1;
  }
  return 0;
}

// Of the last calls, the function that is there most.
static const char* deepest(uintptr_t from) {
  Symbols own = own_symbols();
  const char* places[MOST_NAMES];
  int times[MOST_NAMES], count = 0, most = 0;
  uintptr_t* words = (uintptr_t*)(from & ~(uintptr_t)7);
  for (int i = 0; i < 1000; i++) {
    const char* place = circular_at(&own, words[i]);
    if (!place) continue;
    int k = 0;
    while (k < count && places[k] != place) k++;
    if (k == MOST_NAMES) continue;
    if (k == count) places[count] = place, times[count++] = 0;
    if (++times[k] > times[most]) most = k;
  }
  if (!count) return 0;
  static char told[1000];
  snprintf(told, sizeof told, "%.*s", (int)strcspn(places[most], "\n"), places[most]);
  return told;
}

static uintptr_t stack_at(ucontext_t* then) {
#ifdef __x86_64__
  return then->uc_mcontext.gregs[REG_RSP];
#else
  return then->uc_mcontext.sp;
#endif
}

static void ran_out(int signal, siginfo_t* why, void* context) {
  char* at = why->si_addr;
  if (stack_end && at >= stack_end - NEAR_THE_END && at < stack_end + NEAR_THE_END) {
    uintptr_t from = stack_at(context), can_be_read = ((uintptr_t)at | 4095) + 1;
    too_deep(deepest(from > can_be_read ? from : can_be_read));
  }
  // Anything else is a mistake in this compiler, and ends as it does without this.
  sigaction(signal, &(struct sigaction){ .sa_handler = SIG_DFL }, 0);
}

// Each thread needs memory of its own for this, as its stack is full when it is told.
static void watch_stack(void) {
  pthread_attr_t is;
  size_t size;
  if (pthread_getattr_np(pthread_self(), &is)) return;
  pthread_attr_getstack(&is, (void**)&stack_end, &size);
  pthread_attr_destroy(&is);
  stack_t other = { .ss_size = 1 << 16 };
  other.ss_sp = mmap(0, other.ss_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (other.ss_sp == MAP_FAILED || sigaltstack(&other, 0)) return;
  struct sigaction use = { .sa_sigaction = ran_out, .sa_flags = SA_SIGINFO | SA_ONSTACK };
  sigemptyset(&use.sa_mask);
  sigaction(SIGSEGV, &use, 0);
}
#endif

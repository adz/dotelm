// The compiler as a program: `compiler WANTED LIBRARY-FILES -- FILES` writes a program in C, or says what is wrong.
// It goes after the C that `Compiler.compiled` becomes.

static void write_text(V t, FILE* to) {
  size_t size;
  unsigned char* bytes = bytes_of_text(t, &size, 0);
  fwrite(bytes, 1, size, to);
  free(bytes);
}

static V text_of_file(const char* path) {
  FILE* file = fopen(path, "rb");
  if (!file) fault(path);
  fseek(file, 0, SEEK_END);
  size_t size = ftell(file);
  rewind(file);
  unsigned char* all = malloc(size + 1);
  if (!all || fread(all, 1, size, file) != size) fault(path);
  fclose(file);
  V text = text_of_bytes(all, size, 0);
  free(all);
  return text;
}

// Each is NAME=PATH: the name that the compiler knows the file by, and where it is. One without a name has its path.
static V files(char** first, char** end) {
  V all = 0;
  while (end-- > first) {
    char* path = strchr(*end, '=');
    if (path) *path++ = 0;
    V* one = al(2);
    one[0] = text_of_c(*end);
    one[1] = text_of_file(path ? path : *end);
    all = cons((V)one, all);
  }
  return all;
}

int main(int count, char** given) {
  int split = 2;
  while (split < count && strcmp(given[split], "--")) split++;
  if (split >= count) {
    fputs("usage: compiler WANTED LIBRARY-FILES -- FILES\n", stderr);
    return 2;
  }
  start();
  V wanted = text_of_c(given[1]);
  V answer = MAIN(wanted, files(given + 2, given + split), files(given + split + 1, given + count));
  write_text(P(answer)[1], P(answer)[0] ? stdout : stderr);
  return P(answer)[0] ? 0 : 1;
}

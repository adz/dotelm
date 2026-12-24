// The compiler as a program: `compiler WANTED LIBRARY-FILES -- FILES` writes a program in C, or says what is wrong.
// It goes after the C that `Compiler.compiled` becomes.

static V text_from_utf8(const unsigned char* from, size_t size) {
  S* s = (S*)malloc(8 + size * 2 + 8);
  if (!s) fault("out of memory");
  V at = 0;
  for (size_t i = 0; i < size;) {
    V c = from[i++];
    int more = c < 0x80 ? 0 : c < 0xE0 ? 1 : c < 0xF0 ? 2 : 3;
    if (more) c &= 0x3F >> more;
    for (; more && i < size; more--) c = c << 6 | (from[i++] & 0x3F);
    at += put_char(s->d + at, c);
  }
  s->n = at;
  return (V)s;
}

static void write_utf8(V t, FILE* to) {
  V taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V c = char_at(TX(t), i, &taken);
    if (c < 0x80) {
      putc(c, to);
      continue;
    }
    if (c < 0x800) putc(0xC0 | c >> 6, to);
    else {
      if (c < 0x10000) putc(0xE0 | c >> 12, to);
      else {
        putc(0xF0 | c >> 18, to);
        putc(0x80 | (c >> 12 & 0x3F), to);
      }
      putc(0x80 | (c >> 6 & 0x3F), to);
    }
    putc(0x80 | (c & 0x3F), to);
  }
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
  V text = text_from_utf8(all, size);
  free(all);
  return text;
}

static V files(char** first, char** end) {
  V all = 0;
  while (end-- > first) {
    V* one = al(2);
    one[0] = text_from_utf8((unsigned char*)*end, strlen(*end));
    one[1] = text_of_file(*end);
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
  V wanted = text_from_utf8((unsigned char*)given[1], strlen(given[1]));
  V answer = MAIN(wanted, files(given + 2, given + split), files(given + split + 1, given + count));
  write_utf8(P(answer)[1], P(answer)[0] ? stdout : stderr);
  return P(answer)[0] ? 0 : 1;
}

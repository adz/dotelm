// Values as `Debug.toString` writes them. The compiler writes what goes through each type, and that calls these for the
// parts.

// Longer texts end with an ellipsis, as on .NET.
#define MOST_SHOWN 4000000

static __thread uint16_t* shown;
static __thread V shown_count, shown_room;

static void show_unit(uint16_t unit) {
  if (shown_count > MOST_SHOWN) return;
  if (shown_count == shown_room) {
    shown_room = shown_room ? shown_room * 2 : 256;
    shown = realloc(shown, shown_room * 2);
    if (!shown) fault("out of memory");
  }
  shown[shown_count++] = shown_count > MOST_SHOWN ? 0x2026 : unit;
}

static V show_ascii(const char* from) {
  while (*from) show_unit(*from++);
  return 0;
}

static V show_text(V t) {
  for (V i = 0; i < TX(t)->n; i++) show_unit(TX(t)->d[i]);
  return 0;
}

static void show_quoted(uint16_t unit, char quote) {
  static const char special[] = "\\\n\t\r\v";
  const char* from = unit < 128 ? strchr(special, unit) : 0;
  if (unit == quote || (unit && from)) {
    show_unit('\\');
    show_unit(unit == quote ? quote : "\\ntrv"[from - special]);
  } else if (!unit) show_ascii("\\0");
  else show_unit(unit);
}

static V show_string(V t) {
  show_unit('"');
  for (V i = 0; i < TX(t)->n; i++) show_quoted(TX(t)->d[i], '"');
  show_unit('"');
  return 0;
}

static V show_char(V c) {
  uint16_t units[2];
  V count = put_char(units, c);
  show_unit('\'');
  for (V i = 0; i < count; i++) show_quoted(units[i], '\'');
  show_unit('\'');
  return 0;
}

static V text_shown(V (*show)(V), V value) {
  shown_count = 0;
  show(value);
  S* s = text(shown_count);
  memcpy(s->d, shown, shown_count * 2);
  return (V)s;
}

static V logged(V name, V text, V value) {
  V line = append(append(name, text_ascii(": ")), text);
  size_t size;
  unsigned char* bytes = bytes_of_text(line, &size, 0);
  wait_for_turn();
  fwrite(bytes, 1, size, stderr);
  fputc('\n', stderr);
  free(bytes);
  return value;
}

static V unfinished(V message, const char* at) {
  size_t size;
  unsigned char* bytes = bytes_of_text(message, &size, 0);
  fault_at(at, "F006", "finished code", "Debug.todo: %.*s. Write this part.", (int)size, bytes);
}

static __attribute__((noreturn, cold, noinline)) void not_an_int(const char* name, V number, const char* at) {
  size_t size;
  unsigned char* bytes = bytes_of_text(text_float(number), &size, 0);
  int is_below = fl(number) < 0;
  fault_at(at, "F004", "a Float that fits in an Int",
           "%s %s%.*s%s. Check the number first, with isNaN or isInfinite for example.", name, is_below ? "(" : "",
           (int)size, bytes, is_below ? ")" : "");
}

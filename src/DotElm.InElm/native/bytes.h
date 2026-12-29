// Bytes, as `src/DotElm.Core/Bytes.cs` has them on .NET. Only an encoder that is still making them changes them.
#include <setjmp.h>

typedef struct { V n; unsigned char d[]; } B; // Their number, and they themselves.
#define BY(v) ((B*)(v))

static B* room_for_bytes(V n) {
  B* made = (B*)al(1 + (n + 7) / 8);
  made->n = n;
  return made;
}

static V copy_block(V a) {
  if (!LEFT(a)) return a;
  if (moved(a)) return P(a)[0];
  B* made = room_for_bytes(BY(a)->n);
  memcpy(made->d, BY(a)->d, BY(a)->n);
  return move(a, (V*)made);
}

static V bytes_eq(V a, V b) { return BY(a)->n == BY(b)->n && !memcmp(BY(a)->d, BY(b)->d, BY(a)->n); }

static V show_bytes(V a) {
  char said[40];
  snprintf(said, sizeof said, "<%lld bytes>", (long long)BY(a)->n);
  return show_ascii(said);
}

static V bytes_width(V bytes) { return BY(bytes)->n; }

// `width` says how many bytes an encoder makes, and `write` puts them at a place and gives the place after them.
static V bytes_encode(V width, V write, V encoder) {
  B* made = room_for_bytes(ap(width, 1, &encoder));
  V given[] = { encoder, (V)made, 0 };
  ap(write, 3, given);
  return (V)made;
}

// A decoder that runs out of bytes, or gives up, goes back to `bytes_decode` from wherever it is.
static __thread jmp_buf* decoding;

static __attribute__((noreturn)) void no_more_bytes(void) { longjmp(*decoding, 1); }

static V bytes_decode(V decoder, V bytes) {
  jmp_buf here, *outer = decoding;
  int was_working = working;
  V given[] = { bytes, 0 };
  if (!setjmp(here)) {
    decoding = &here;
    V pair = ap(decoder, 2, given);
    decoding = outer;
    return just(P(pair)[1]);
  }
  decoding = outer;
  // The decoder was in a function with a work area of its own, which nobody has left.
  if (working && !was_working) {
    next_free = kept_free;
    free_end = kept_end;
    area_end = kept_area_end;
    working = 0;
  }
  return NOTHING;
}

static V bytes_decodeFailure(V bytes, V offset) { no_more_bytes(); }

// READING

static const unsigned char* bytes_at(V bytes, V offset, V count) {
  if (count < 0 || offset < 0 || count > BY(bytes)->n - offset) no_more_bytes();
  return BY(bytes)->d + offset;
}

static V read_pair(V offset, V value) {
  V* pair = al(2);
  pair[0] = offset;
  pair[1] = value;
  return (V)pair;
}

static uint64_t number_at(V little, V bytes, V offset, int size) {
  const unsigned char* from = bytes_at(bytes, offset, size);
  uint64_t number = 0;
  for (int i = 0; i < size; i++) number = number << 8 | from[little ? size - 1 - i : i];
  return number;
}

static V bytes_read_i8(V bytes, V offset) { return read_pair(offset + 1, (int8_t)number_at(0, bytes, offset, 1)); }
static V bytes_read_u8(V bytes, V offset) { return read_pair(offset + 1, number_at(0, bytes, offset, 1)); }

#define READS(name, size, value) \
  static V bytes_read_##name(V little, V bytes, V offset) { \
    uint64_t number = number_at(little, bytes, offset, size); \
    return read_pair(offset + size, value); \
  }

static double real_of_32(uint32_t number) {
  float real;
  memcpy(&real, &number, 4);
  return real;
}

static double real_of_64(uint64_t number) {
  double real;
  memcpy(&real, &number, 8);
  return real;
}

READS(i16, 2, (int16_t)number)
READS(u16, 2, number)
READS(i32, 4, (int32_t)number)
READS(u32, 4, number)
READS(f32, 4, vf(real_of_32(number)))
READS(f64, 8, vf(real_of_64(number)))

static V bytes_read_bytes(V count, V bytes, V offset) {
  const unsigned char* from = bytes_at(bytes, offset, count);
  B* made = room_for_bytes(count);
  memcpy(made->d, from, count);
  return read_pair(offset + count, (V)made);
}

// UTF-8 without any checks, as Elm reads it: a character that starts before the end is read whole.
static V bytes_read_string(V count, V bytes, V offset) {
  if (count <= 0) return read_pair(offset, (V)&empty_text);
  bytes_at(bytes, offset, count);
  V end = offset + count, units = 0;
  for (V at = offset, size; at < end; at += size) {
    int first = BY(bytes)->d[at];
    size = first < 0x80 ? 1 : (first & 0xE0) == 0xC0 ? 2 : (first & 0xF0) == 0xE0 ? 3 : 4;
    bytes_at(bytes, at, size);
    units += size == 4 ? 2 : 1;
  }
  S* made = text(units);
  const unsigned char* from = BY(bytes)->d + offset;
  for (uint16_t* to = made->d; to < made->d + units;) {
    int first = *from++;
    if (first < 0x80) *to++ = first;
    else if ((first & 0xE0) == 0xC0) {
      *to++ = (first & 0x1F) << 6 | (from[0] & 0x3F);
      from += 1;
    } else if ((first & 0xF0) == 0xE0) {
      *to++ = (first & 0xF) << 12 | (from[0] & 0x3F) << 6 | (from[1] & 0x3F);
      from += 2;
    } else {
      int code = ((first & 7) << 18 | (from[0] & 0x3F) << 12 | (from[1] & 0x3F) << 6 | (from[2] & 0x3F)) - 0x10000;
      *to++ = (code >> 10) + 0xD800;
      *to++ = code % 0x400 + 0xDC00;
      from += 3;
    }
  }
  return read_pair(from - BY(bytes)->d, (V)made);
}

// WRITING. Numbers that are too large lose their upper bits, as in Elm.

static V put_number(V bytes, V offset, uint64_t number, V little, int size) {
  unsigned char* to = BY(bytes)->d + offset;
  for (int i = 0; i < size; i++) to[little ? i : size - 1 - i] = number >> 8 * i;
  return offset + size;
}

static V bytes_write_i8(V bytes, V offset, V number) { return put_number(bytes, offset, number, 0, 1); }

static V bytes_write_i16(V bytes, V offset, V number, V little) { return put_number(bytes, offset, number, little, 2); }

static V bytes_write_i32(V bytes, V offset, V number, V little) { return put_number(bytes, offset, number, little, 4); }

#define bytes_write_u8 bytes_write_i8
#define bytes_write_u16 bytes_write_i16
#define bytes_write_u32 bytes_write_i32

// Processors and C compilers do not agree on the bits of what is no number, so it always gets the usual ones.
static V bytes_write_f32(V bytes, V offset, V number, V little) {
  float real = fl(number);
  uint32_t same_bits;
  memcpy(&same_bits, &real, 4);
  if (isnan(real)) same_bits = 0x7FC00000;
  return put_number(bytes, offset, same_bits, little, 4);
}

static V bytes_write_f64(V bytes, V offset, V number, V little) {
  double real = fl(number);
  uint64_t same_bits;
  memcpy(&same_bits, &real, 8);
  if (isnan(real)) same_bits = 0x7FF8000000000000;
  return put_number(bytes, offset, same_bits, little, 8);
}

static V bytes_write_bytes(V bytes, V offset, V from) {
  memcpy(BY(bytes)->d + offset, BY(from)->d, BY(from)->n);
  return offset + BY(from)->n;
}

// Half of a pair of surrogates, which is no character, is written as U+FFFD.
static V bytes_getStringWidth(V t) {
  V width = 0, taken;
  for (V i = 0; i < TX(t)->n; i += taken) {
    V c = char_at(TX(t), i, &taken);
    width += c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4;
  }
  return width;
}

static V bytes_write_string(V bytes, V offset, V t) {
  size_t size;
  unsigned char* made = bytes_of_text(t, &size, 0);
  memcpy(BY(bytes)->d + offset, made, size);
  free(made);
  return offset + size;
}

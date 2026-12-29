// Whole files as bytes. They are not in `files.h`, as the C of the last compiler includes that before `bytes.h`.

static V read_bytes_now(V* given) {
  PathUnit* path = path_of(given[0]);
  unsigned char* bytes;
  size_t size;
  int found = bytes_of_file(path, &bytes, &size);
  V answer = found < 0 ? system_problem() : found ? 0 : missing_file(path);
  free(path);
  if (found <= 0) return answer;
  B* made = room_for_bytes(size);
  memcpy(made->d, bytes, size);
  free(bytes);
  return succeed((V)made, copy_block);
}

static V write_bytes_now(V* given) {
  PathUnit* path = path_of(given[0]);
  V answer = write_over(path, BY(given[1])->d, BY(given[1])->n) ? system_problem() : succeed(0, same);
  free(path);
  return answer;
}

static V FileSystem_Raw_readAllBytes(V path) { return asked(read_bytes_now, 1, path, 0); }

static V FileSystem_Raw_writeAllBytes(V path, V bytes) {
  static const Copier copies[] = { copy_text, copy_block };
  V given[] = { path, bytes };
  return asked_with(write_bytes_now, copies, 2, given);
}

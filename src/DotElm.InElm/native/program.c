// A program for the command line. It goes after the C that `Compiler.compiled` makes of it.

static int main_program(int count, char** given) {
  start();
  begin();
  return run_command(MAIN(), count, given);
}

int main(int count, char** given) {
  return deeply(main_program, count, given);
}

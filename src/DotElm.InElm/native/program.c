// A program for the command line. It goes after the C that `Compiler.compiled` makes of it.

int main(int count, char** given) {
  start();
  begin();
  return run_command(MAIN(), count, given);
}

// The module Connection.Raw: TCP, with a time limit on everything that can wait. Its words for failures are those on
// .NET.
#ifndef _WIN32
#include <arpa/inet.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/socket.h>
#include <time.h>

static const char* const late = "nothing came of it in time";
static const char* const lost = "the connection was lost";

static V passed_ms(void) {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return (V)t.tv_sec * 1000 + t.tv_nsec / 1000000;
}

// 1 when ready, 0 when the time has run out, -1 for a fault.
static int wait_for(int file, short what, V until) {
  for (;;) {
    V left = until - passed_ms();
    struct pollfd one = { file, what, 0 };
    int ready = poll(&one, 1, left < 0 ? 0 : left > 1000000 ? 1000000 : (int)left);
    if (ready > 0) return 1;
    if (ready < 0 && errno != EINTR) return -1;
    if (ready == 0 && passed_ms() >= until) return 0;
  }
}

static V tcp_now(V* given) {
  if (given[1] < 1 || given[1] > 65535) {
    char why[64];
    snprintf(why, sizeof why, "there is no port %lld", (long long)given[1]);
    return failed_because(why);
  }
  if (given[2] <= 0) return failed_because(late);
  char* host = path_of(given[0]);
  struct sockaddr_in to = { .sin_family = AF_INET, .sin_port = htons(given[1]) };
  int is_address = inet_pton(AF_INET, host, &to.sin_addr) == 1;
  free(host);
  // Looking up a name can take longer than any limit.
  if (!is_address) return failed_because("a program in C connects to an address such as 192.168.1.10, not to a name");
  int file = socket(AF_INET, SOCK_STREAM | SOCK_CLOEXEC | SOCK_NONBLOCK, 0), at_once = 1, problem = 0;
  if (file < 0) return failed_because(strerror(errno));
  setsockopt(file, IPPROTO_TCP, TCP_NODELAY, &at_once, sizeof at_once);
  if (connect(file, (struct sockaddr*)&to, sizeof to)) {
    problem = errno;
    if (problem == EINPROGRESS) {
      int ready = wait_for(file, POLLOUT, passed_ms() + given[2]);
      socklen_t size = sizeof problem;
      if (ready > 0) getsockopt(file, SOL_SOCKET, SO_ERROR, &problem, &size);
      if (ready == 0) {
        close(file);
        return failed_because(late);
      }
    }
  }
  if (problem) {
    close(file);
    return failed_because("nothing accepts a connection there");
  }
  // Closing sets the number to -1, so that a connection used after that is not another one.
  int* kept = malloc(sizeof *kept);
  if (!kept) fault("out of memory");
  *kept = file;
  return succeed((V)kept, same);
}

static V copy_bytes(V a) {
  V first = 0, *last = &first;
  for (; a; a = P(a)[1]) {
    V* p = P(cons(P(a)[0], 0));
    *last = (V)p;
    last = p + 1;
  }
  return first;
}

static V receive_now(V* given) {
  int file = *(int*)given[1];
  if (file < 0) return failed_because(lost);
  if (given[0] <= 0) return failed_because(late);
  unsigned char bytes[4096];
  V until = passed_ms() + given[0];
  for (;;) {
    ssize_t got = read(file, bytes, sizeof bytes);
    if (got > 0) {
      V all = 0;
      while (got-- > 0) all = cons(bytes[got], all);
      return succeed(all, copy_bytes);
    }
    if (got == 0) return failed_because("the other side closed the connection");
    if (errno == EINTR) continue;
    if (errno != EAGAIN) return failed_because(lost);
    int ready = wait_for(file, POLLIN, until);
    if (ready <= 0) return failed_because(ready ? lost : late);
  }
}

static V send_now(V* given) {
  int file = *(int*)given[2];
  for (V rest = given[1]; rest; rest = P(rest)[1]) {
    V value = P(rest)[0];
    if (value < 0 || value > 255) {
      char why[64];
      snprintf(why, sizeof why, "a byte is 0 to 255, not %lld", (long long)value);
      return failed_because(why);
    }
  }
  if (file < 0) return failed_because(lost);
  if (given[0] <= 0) return failed_because(late);
  V until = passed_ms() + given[0];
  for (V rest = given[1]; rest;) {
    unsigned char bytes[4096];
    size_t size = 0;
    for (; rest && size < sizeof bytes; rest = P(rest)[1]) bytes[size++] = P(rest)[0];
    for (size_t done = 0; done < size;) {
      // Without the signal that would end the program when the other side has gone.
      ssize_t sent = send(file, bytes + done, size - done, MSG_NOSIGNAL);
      if (sent >= 0) done += sent;
      else if (errno == EAGAIN) {
        int ready = wait_for(file, POLLOUT, until);
        if (ready <= 0) return failed_because(ready ? lost : late);
      } else if (errno != EINTR) return failed_because(lost);
    }
  }
  return succeed(0, same);
}

static V close_now(V* given) {
  int* file = (int*)given[0];
  if (*file >= 0) close(*file);
  *file = -1;
  return succeed(0, same);
}

static V passed_now(V* given) { return succeed(passed_ms(), same); }

static V copy_bytes_left(V a) { return LEFT(a) ? copy_bytes(a) : a; }
static const Copier with_host[] = { copy_text, 0, 0 }, with_bytes[] = { 0, copy_bytes_left, 0 }, only_words[] = { 0, 0 };

static V Connection_Raw_tcp(V host, V port, V limit) {
  return asked_with(tcp_now, with_host, 3, (V[]){ host, port, limit });
}
static V Connection_Raw_receive(V limit, V connection) {
  return asked_with(receive_now, only_words, 2, (V[]){ limit, connection });
}
static V Connection_Raw_send(V limit, V bytes, V connection) {
  return asked_with(send_now, with_bytes, 3, (V[]){ limit, bytes, connection });
}
static V Connection_Raw_close(V connection) { return asked_with(close_now, only_words, 1, (V[]){ connection }); }
static V Connection_Raw_passed(void) { return asked_with(passed_now, only_words, 0, (V[]){ 0 }); }
#endif

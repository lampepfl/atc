// The terminal calls of the native client. Kept in C because the layouts of termios and
// winsize and the numbers of signals and ioctls differ between Linux and macOS.
#define _GNU_SOURCE // strict C hides signals and ioctls: this shows them on Linux,
#define _DARWIN_C_SOURCE // and this on macOS
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

static struct termios original;
static volatile sig_atomic_t is_raw = 0;
static volatile sig_atomic_t ended_by = 0;
static char reports_on[64], reports_off[64];

static void put(const char *text) {
  size_t left = strlen(text);
  while (left > 0) {
    ssize_t n = write(STDOUT_FILENO, text, left);
    if (n < 0 && errno != EINTR) return;
    if (n > 0) { text += n; left -= (size_t)n; }
  }
}

static int enter_raw(void) {
  struct termios raw = original;
  // Ctrl-C, Ctrl-Z and Ctrl-V arrive as keys, Enter as CR; output processing stays on.
  raw.c_lflag &= ~(tcflag_t)(ICANON | ECHO | IEXTEN | ISIG);
  raw.c_iflag &= ~(tcflag_t)(IXON | ICRNL | INLCR);
  raw.c_cc[VMIN] = 1;
  raw.c_cc[VTIME] = 0;
  if (tcsetattr(STDIN_FILENO, TCSADRAIN, &raw) != 0) return -1;
  is_raw = 1;
  put(reports_on);
  return 0;
}

// Only async-signal-safe calls: a signal handler uses it too.
static void leave_raw(void) {
  if (!is_raw) return;
  is_raw = 0;
  put(reports_off);
  tcsetattr(STDIN_FILENO, TCSADRAIN, &original);
}

// The first signal ends the read, which lets the program end in order; should that take
// too long, the alarm ends it.
static void on_end(int signal_number) {
  if (signal_number == SIGALRM || ended_by != 0) {
    leave_raw();
    _exit(128 + (ended_by != 0 ? ended_by : signal_number));
  }
  ended_by = signal_number;
  leave_raw();
  alarm(3);
}

int atc_terminal_open(const char *on, const char *off) {
  if (tcgetattr(STDIN_FILENO, &original) != 0) return -1;
  strncpy(reports_on, on, sizeof reports_on - 1);
  strncpy(reports_off, off, sizeof reports_off - 1);
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = on_end;
  sigemptyset(&action.sa_mask);
  sigaction(SIGTERM, &action, NULL);
  sigaction(SIGHUP, &action, NULL);
  sigaction(SIGALRM, &action, NULL);
  return enter_raw();
}

void atc_terminal_close(void) { leave_raw(); }

// The signal that asked the program to end, or 0.
int atc_ended_by(void) { return ended_by; }

// Columns and rows as columns * 65536 + rows; 0 when unknown.
int atc_terminal_size(void) {
  struct winsize size;
  if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &size) != 0) return 0;
  return ((int)size.ws_col << 16) | (int)size.ws_row;
}

// Bytes read into `into`; 0 at the end of the input, -2 when none came in `timeout` ms.
int atc_terminal_read(char *into, int capacity, int timeout) {
  struct pollfd input = {STDIN_FILENO, POLLIN, 0};
  if (ended_by != 0) return 0;
  int events = poll(&input, 1, timeout);
  if (ended_by != 0) return 0;
  if (events == 0 || (events < 0 && errno == EINTR)) return -2;
  if (events < 0) return 0;
  ssize_t n = read(STDIN_FILENO, into, (size_t)capacity);
  if (n < 0 && (errno == EINTR || errno == EAGAIN)) return -2;
  return n < 0 ? 0 : (int)n;
}

// Ctrl-Z: stop the whole job, and go on when the shell continues it.
void atc_suspend(void) {
  leave_raw();
  kill(0, SIGTSTP);
  enter_raw();
}

static void ignore(int signal_number) { (void)signal_number; }

// Let a write to a pipe nobody reads fail with an error instead of ending the program. A
// handler, unlike SIG_IGN, is not passed on to the server and what that starts.
void atc_report_broken_pipes(void) {
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = ignore;
  action.sa_flags = SA_RESTART;
  sigemptyset(&action.sa_mask);
  sigaction(SIGPIPE, &action, NULL);
}

// POSIX terminal primitives for the native client. Kept in C because `termios` and `winsize`
// layouts as well as signal and ioctl numbers differ between Linux and macOS.
#define _GNU_SOURCE // expose POSIX/GNU signal and ioctl definitions on Linux
#define _DARWIN_C_SOURCE // and on macOS
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

enum { ATC_EOF = 0, ATC_EXPIRED = -2 };

static struct termios original;
static volatile sig_atomic_t is_raw = 0;
static volatile sig_atomic_t ended_by = 0;
static int atexit_registered = 0;
static char reports_on[64], reports_off[64];
static size_t reports_on_len = 0, reports_off_len = 0;

// Async-signal-safe write loop (takes precomputed length to avoid `strlen` in handlers).
static void put_bytes(const char *text, size_t left) {
  while (left > 0) {
    ssize_t n = write(STDOUT_FILENO, text, left);
    if (n > 0) {
      text += n;
      left -= (size_t)n;
    } else if (n < 0 && errno == EINTR) {
      continue;
    } else {
      return;
    }
  }
}

static int tcsetattr_retry(int action, const struct termios *attrs) {
  int ret;
  do {
    ret = tcsetattr(STDIN_FILENO, action, attrs);
  } while (ret != 0 && errno == EINTR);
  return ret;
}

static int enter_raw(void) {
  struct termios raw = original;
  // Deliver Ctrl-C, Ctrl-Z, and Ctrl-V as raw keys and Enter as CR; keep output processing on.
  raw.c_lflag &= ~(tcflag_t)(ICANON | ECHO | IEXTEN | ISIG);
  raw.c_iflag &= ~(tcflag_t)(IXON | ICRNL | INLCR | IGNCR);
  raw.c_cc[VMIN] = 1;
  raw.c_cc[VTIME] = 0;
  if (tcsetattr_retry(TCSADRAIN, &raw) != 0) return -1;
  __atomic_store_n(&is_raw, 1, __ATOMIC_RELEASE);
  put_bytes(reports_on, reports_on_len);
  return 0;
}

// Only async-signal-safe calls: invoked from both normal cleanup and signal handlers.
static void leave_raw_mode(int action) {
  if (!__atomic_exchange_n(&is_raw, 0, __ATOMIC_ACQ_REL)) return;
  put_bytes(reports_off, reports_off_len);
  tcsetattr_retry(action, &original);
}

static void leave_raw_atexit(void) { leave_raw_mode(TCSANOW); }

// First termination signal restores the terminal and breaks out of `poll` so the client can
// shut down cleanly; a second signal or the 3-second alarm forces immediate exit.
static void on_end(int signal_number) {
  int saved_errno = errno;
  int previous = __atomic_load_n(&ended_by, __ATOMIC_ACQUIRE);
  if (signal_number == SIGALRM || previous != 0) {
    leave_raw_mode(TCSANOW);
    _exit(128 + (previous != 0 ? previous : signal_number));
  }
  __atomic_store_n(&ended_by, signal_number, __ATOMIC_RELEASE);
  alarm(3);
  leave_raw_mode(TCSANOW);
  errno = saved_errno;
}

int atc_terminal_open(const char *on, const char *off) {
  int ret;
  do {
    ret = tcgetattr(STDIN_FILENO, &original);
  } while (ret != 0 && errno == EINTR);
  if (ret != 0) return -1;

  strncpy(reports_on, on, sizeof reports_on - 1);
  reports_on[sizeof reports_on - 1] = '\0';
  reports_on_len = strlen(reports_on);

  strncpy(reports_off, off, sizeof reports_off - 1);
  reports_off[sizeof reports_off - 1] = '\0';
  reports_off_len = strlen(reports_off);

  if (enter_raw() != 0) return -1;

  if (!atexit_registered) {
    atexit(leave_raw_atexit);
    atexit_registered = 1;
  }

  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = on_end;
  sigemptyset(&action.sa_mask);
  sigaddset(&action.sa_mask, SIGINT);
  sigaddset(&action.sa_mask, SIGTERM);
  sigaddset(&action.sa_mask, SIGHUP);
  sigaddset(&action.sa_mask, SIGALRM);
  sigaction(SIGINT, &action, NULL);
  sigaction(SIGTERM, &action, NULL);
  sigaction(SIGHUP, &action, NULL);
  sigaction(SIGALRM, &action, NULL);
  return 0;
}

void atc_terminal_close(void) { leave_raw_mode(TCSADRAIN); }

// Returns the signal number that requested shutdown, or 0.
int atc_ended_by(void) { return __atomic_load_n(&ended_by, __ATOMIC_ACQUIRE); }

// Columns and rows packed as `(columns << 16) | rows`; 0 when unavailable.
// SIGWINCH is intentionally left uncaught so background Scala Native threads do not see
// spurious EINTR; the input loop polls this on each read tick instead.
int atc_terminal_size(void) {
  struct winsize size;
  int ret;
  do {
    ret = ioctl(STDOUT_FILENO, TIOCGWINSZ, &size);
  } while (ret != 0 && errno == EINTR);
  if (ret != 0) return 0;
  return (int)(((unsigned int)size.ws_col << 16) | (unsigned int)size.ws_row);
}

// Read up to `capacity` bytes into `into`; returns ATC_EOF (0) at EOF/shutdown or
// ATC_EXPIRED (-2) when no input arrives within `timeout` ms.
int atc_terminal_read(char *into, int capacity, int timeout) {
  if (capacity <= 0) return ATC_EXPIRED;
  if (timeout < 0) timeout = 0;
  if (__atomic_load_n(&ended_by, __ATOMIC_ACQUIRE) != 0) return ATC_EOF;
  struct pollfd input = {STDIN_FILENO, POLLIN, 0};
  int events = poll(&input, 1, timeout);
  if (__atomic_load_n(&ended_by, __ATOMIC_ACQUIRE) != 0) return ATC_EOF;
  if (events == 0 || (events < 0 && errno == EINTR)) return ATC_EXPIRED;
  if (events < 0) return ATC_EOF;
  if (!(input.revents & POLLIN) && (input.revents & (POLLHUP | POLLERR | POLLNVAL))) {
    return ATC_EOF;
  }
  ssize_t n = read(STDIN_FILENO, into, (size_t)capacity);
  if (__atomic_load_n(&ended_by, __ATOMIC_ACQUIRE) != 0) return ATC_EOF;
  if (n < 0 && (errno == EINTR || errno == EAGAIN || errno == EWOULDBLOCK)) return ATC_EXPIRED;
  return n <= 0 ? ATC_EOF : (int)n;
}

// Ctrl-Z: restore cooked mode, stop the process group, and re-enter raw mode upon resume.
void atc_suspend(void) {
  leave_raw_mode(TCSADRAIN);
  kill(0, SIGTSTP);
  if (__atomic_load_n(&ended_by, __ATOMIC_ACQUIRE) == 0) enter_raw();
}

static void ignore(int signal_number) { (void)signal_number; }

// Turn SIGPIPE into EPIPE errors instead of terminating the client. Using a no-op handler
// rather than SIG_IGN ensures exec'd child processes reset SIGPIPE to default behavior.
void atc_report_broken_pipes(void) {
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = ignore;
  action.sa_flags = SA_RESTART;
  sigemptyset(&action.sa_mask);
  sigaction(SIGPIPE, &action, NULL);
}

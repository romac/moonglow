// Minimal POSIX boundary. The Lean runtime owns decoding and screen output.
#include <errno.h>
#include <poll.h>
#include <signal.h>
#include <stdint.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

static struct termios saved;
static volatile sig_atomic_t interrupted;
static const int signals[] = { SIGINT, SIGTERM, SIGHUP };
static struct sigaction previous[3];
static int active;

static void interrupt(int sig) {
    interrupted = sig;
}

static void restore_handlers(int count) {
    while (count > 0) {
        --count;
        sigaction(signals[count], &previous[count], NULL);
    }
}

uint32_t moonglow_start(void) {
    if (active || !isatty(STDOUT_FILENO) || tcgetattr(STDIN_FILENO, &saved))
        return 1;

    struct termios raw = saved;
    cfmakeraw(&raw);
    struct sigaction action = { .sa_handler = interrupt };
    sigemptyset(&action.sa_mask);
    interrupted = 0;
    for (int i = 0; i < 3; ++i) {
        if (sigaction(signals[i], &action, &previous[i])) {
            restore_handlers(i);
            return 1;
        }
    }
    if (tcsetattr(STDIN_FILENO, TCSANOW, &raw)) {
        restore_handlers(3);
        return 1;
    }
    active = 1;
    return 0;
}

uint32_t moonglow_stop(void) {
    int result;
    do {
        result = tcsetattr(STDIN_FILENO, TCSANOW, &saved);
    } while (result && errno == EINTR);
    restore_handlers(3);
    active = 0;
    return result != 0;
}

uint32_t moonglow_size(void) {
    struct winsize ws;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws)) return 0;
    return ((uint32_t)ws.ws_row << 16) | ws.ws_col;
}

// 0..255 are bytes, 256 is a timeout and 257 ends the session.
uint32_t moonglow_read(uint32_t timeout) {
    if (interrupted) return 257;
    struct pollfd fd = { .fd = STDIN_FILENO, .events = POLLIN };
    int ready = poll(&fd, 1, (int)timeout);
    if (!ready || (ready < 0 && errno == EINTR)) return 256;
    if (ready < 0) return 257;
    unsigned char byte;
    ssize_t n = read(STDIN_FILENO, &byte, 1);
    if (n < 0 && errno == EINTR) return 256;
    return n == 1 ? byte : 257;
}

// Start a helper program (HiGHS, SDPB) without copying this process.
// fork() asks the kernel to be ready to copy the whole heap; with tens of GB of exact work in it the request is refused
// ("Cannot allocate memory") though the child needs almost nothing. posix_spawn (glibc: clone with
// CLONE_VM | CLONE_VFORK) shares the memory until the child's exec, so nothing is asked for.
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <initializer_list>
#include <sys/wait.h>
#include <time.h>

extern "C" {

// Every program is started in a process group of its own, so that it can be stopped together with the processes that it
// started, and nothing else.

// Run argv[0] (an absolute path) with the environment envp, standard input from /dev/null, standard output and error
// written to `log` (truncated). Returns 0 and the process id in *pid, or the error number.
int efr_spawn(const char* log, char* const* argv, char* const* envp, int* pid) {
  posix_spawn_file_actions_t fa;
  posix_spawnattr_t at;
  int e = posix_spawn_file_actions_init(&fa);
  if (e) return e;
  e = posix_spawnattr_init(&at);
  if (e) { posix_spawn_file_actions_destroy(&fa); return e; }
  // the runtime system ignores or blocks some signals: the child starts with the defaults and nothing blocked
  sigset_t none, def;
  sigemptyset(&none);
  sigemptyset(&def);
  for (int s : {SIGINT, SIGQUIT, SIGPIPE, SIGTERM, SIGVTALRM, SIGTSTP}) sigaddset(&def, s);
  if (!e) e = posix_spawnattr_setsigmask(&at, &none);
  if (!e) e = posix_spawnattr_setsigdefault(&at, &def);
  if (!e) e = posix_spawnattr_setflags(&at, POSIX_SPAWN_SETSIGMASK | POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETPGROUP);
  if (!e) e = posix_spawnattr_setpgroup(&at, 0);
  if (!e) e = posix_spawn_file_actions_addopen(&fa, 0, "/dev/null", O_RDONLY, 0);
  if (!e) e = posix_spawn_file_actions_addopen(&fa, 1, log, O_WRONLY | O_CREAT | O_TRUNC, 0666);
  if (!e) e = posix_spawn_file_actions_adddup2(&fa, 1, 2);
  pid_t p = 0;
  if (!e) e = posix_spawn(&p, argv[0], &fa, &at, argv, envp);
  posix_spawnattr_destroy(&at);
  posix_spawn_file_actions_destroy(&fa);
  *pid = (int)p;
  return e;
}

// Wait until it has ended, but keep its exit code, and with it its process id, for efr_reap.
void efr_wait(int pid) {
  siginfo_t info;
  while (waitid(P_PID, (id_t)pid, &info, WEXITED | WNOWAIT) < 0 && errno == EINTR) {}
}

// Stop it, before efr_reap: SIGTERM to its process group, and SIGKILL when it has ended or 10 seconds later. The time is for
// mpirun, whose ranks are in other process groups: on SIGTERM it ends them itself. The SIGKILL is for processes of the
// group that outlive the first one. The process id cannot belong to another process yet, since it has not been reaped.
void efr_stop(int pid) {
  kill(-(pid_t)pid, SIGTERM);
  for (int tenths = 0; tenths < 100; tenths++) {
    siginfo_t info;
    info.si_pid = 0;
    if (waitid(P_PID, (id_t)pid, &info, WEXITED | WNOWAIT | WNOHANG) < 0 ? errno != EINTR : info.si_pid != 0) break;
    timespec tenth = {0, 100000000};
    nanosleep(&tenth, nullptr);
  }
  kill(-(pid_t)pid, SIGKILL);
}

// Its exit code, minus the signal that ended it, or -1000 - errno. Waits for its end if necessary.
int efr_reap(int pid) {
  int st = 0;
  while (waitpid((pid_t)pid, &st, 0) < 0)
    if (errno != EINTR) return -1000 - errno;
  if (WIFEXITED(st)) return WEXITSTATUS(st);
  return WIFSIGNALED(st) ? -WTERMSIG(st) : -1000;
}

}

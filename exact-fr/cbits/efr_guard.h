// efr_guard.h: how the C++ code ends the process when it cannot go on. An exception that reached Haskell would abort the
// process without a message, and after a failure inside FLINT its state cannot be used any more. So the process ends with a
// message and the exit code 70, and no Haskell handler runs.
#ifndef EFR_GUARD_H
#define EFR_GUARD_H

#include <cstdio>
#include <cstdlib>
#include <exception>
#include <new>

[[noreturn]] inline void end_process(const char *function, const char *why) {
  std::fprintf(stderr, "exact-fr: %s in %s; exiting\n", why, function);
  std::fflush(stderr);
  std::_Exit(70);
}

// The result of body(). An exception that it throws ends the process.
template <class F>
int without_exceptions(const char *function, F body) {
  try {
    return body();
  } catch (const std::bad_alloc &) {
    end_process(function, "out of memory");
  } catch (const std::exception &e) {
    end_process(function, e.what());
  } catch (...) {
    end_process(function, "unknown exception");
  }
}

#endif

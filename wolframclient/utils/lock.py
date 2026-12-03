from __future__ import absolute_import, print_function, unicode_literals

from threading import Lock as _Lock

# A thread lock is enough: it only guards in-process state (the lazy update of the
# encoder dispatch table) against concurrent threads. multiprocessing.Lock is avoided:
# it needs a named semaphore, which Jython and gVisor lack, and under the forkserver or
# spawn start method (the defaults on Linux since Python 3.14 and on macOS) creating one
# starts multiprocessing's resource tracker, a process that inherits sys.stderr and
# lives as long as the interpreter.

_lock = _Lock()


def Lock():
    return _lock

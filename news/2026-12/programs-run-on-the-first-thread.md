# Short programs start faster: no second thread

A Raku call needs much more stack than a process starts with, so `mutsu` used to run every program on
a second thread with a 256 MB stack. It now gives its first thread a stack of that size instead. That
saves creating the thread, and the memory every thread gets for itself.

`say "hello"` takes 5.1 ms instead of 5.5, `string-concat` 10.3 instead of 11.2, `method-call` 12.4
instead of 13.3 (medians of interleaved runs). How deep a program can recurse is unchanged.

The helper that moves the code of longer programs onto 2 MiB pages now starts only in a program that
is still busy after 30 ms. A program that only sleeps or waits for input no longer spends 32 MB on it.

When the program's native stack does run out, the crash report says so next to the fault address, and
the process ends with `SIGSEGV`; it was `SIGABRT` after Rust's own message.

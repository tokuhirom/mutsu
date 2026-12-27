# `mutsu` starts about a sixth faster again

Nearly all the time of `say "hello"` is the kernel mapping mutsu's code in, page by page. A linker
script gathers the functions start-up runs into one place, so that few pages are needed. Since the
split into crates most of its lines named functions that had moved, and the script no longer did its
job: 29% of them matched, and a start touched 470 separate stretches of code. It is generated anew,
also covers functions that a profile-guided build or the compiler's merging of equal functions files
under another name, and `scripts/pgo-build.sh` now warns when it goes stale.

The wait before a long-running program's code moves to 2 MiB pages no longer takes a thread of its
own: the process's first thread does it, which was idle.

`say "hello"` takes 6.3 ms instead of 7.6 ms on one machine, with 925 page faults instead of 1,209.
Memory in use does not grow; a short program maps about 16 MB less of the executable.

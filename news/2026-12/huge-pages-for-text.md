# Long-running programs run mutsu's code from 2 MiB pages

On Linux x86_64, a program that runs for more than 0.3 s gets the first 32 MiB
of mutsu's code copied onto 2 MiB pages (ADR-24071). Programs that spread their
time over many modules wait less for code: 6 to 8% less wall time on three of the
Raku-Application-Benchmarks. Startup time does not change.

The cost is up to 32 MiB more memory per process. It does nothing when less than
2 GiB is available, when transparent huge pages are off, or when the system
forbids new executable pages. `MUTSU_HUGE_TEXT=off` turns it off.

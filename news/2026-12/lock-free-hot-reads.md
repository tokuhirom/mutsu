# Three hot-path reads no longer take a lock

The bare-metal measurement of #23053 found three reads that locked an uncontended `RwLock` for data that does not need one ([#23198](https://github.com/tokuhirom/mutsu/issues/23198)):

- `is_thread_clone()`, asked by every generic `@`/`%` read, locked the output sink to read a flag fixed at construction. It is now a field of `IoState`.
- `eval_unit_parent()`, asked by each arithmetic operation once any user candidate of that operator exists, locked a process-wide map that is empty in a program without `EVAL`. A flag now answers that case.
- The user-subscript gates locked the routine tables to compare the function table's version with their memo. The version is now remembered under the registry write generation. Debug builds check it against the table on every use.

Atomic instructions executed drop by 19% on Quantile-regression-fittings and 23% on Classification. The time saved is small: about 2% of the cycles on the first, within noise on the second.

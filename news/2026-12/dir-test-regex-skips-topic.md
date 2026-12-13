# `dir(:test(rx))` no longer binds the topic for each entry

A `dir` whose `:test` is a regex (or any other non-routine) smartmatched each
entry after writing it into `$_` and restoring the caller's topic, four
environment writes per entry that a smartmatch never reads. They are skipped
now, and only a callable test sees the entry as its topic. A warm
`use Readline`, whose 280 `is native(LIBREADLINE)` traits each list a system
library directory, drops from 8.81G to 7.48G instructions (#18003).

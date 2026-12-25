# `run(:out, :err)` no longer hangs on a large output

`run` and `shell` read the captured stdout to its end before they looked at
stderr, so a command that wrote more to stderr than a pipe holds (64 KB on
Linux) hung (#24040). Both pipes are read together now, also for a process with
an input pipe, and a large output passed on with `:in($other.out)` is written
while the output of the receiving process is read.

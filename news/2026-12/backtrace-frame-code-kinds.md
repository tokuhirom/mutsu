# Backtrace frames answer the right kind of code

`Backtrace.new`'s own head frame now reports a `Method` of `Backtrace` (it was a `Sub` in `GLOBAL`),
and the frame of an anonymous block reports a `Block` rather than a `Routine`, as in rakudo (#21860).
Code that finds its caller's package by walking a backtrace for the first `Routine` outside itself,
as Log::Any does for its log category, now finds the right one.

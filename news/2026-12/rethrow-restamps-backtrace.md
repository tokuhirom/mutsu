# A re-thrown exception carries the site that re-threw it

On rakudo, `.throw` sets the exception's backtrace to the current throw
site, also when the exception was thrown before. `die $exception` calls
`.throw`, so it does the same. mutsu kept the backtrace of the first throw,
so an exception stored and thrown again pointed at where it had first been
raised (#20191).

`.throw` and `die $exception` now re-stamp the frames. Two cases keep the
frames they have:

- `.rethrow`;
- `.throw($backtrace)`, which takes the frames it is given.

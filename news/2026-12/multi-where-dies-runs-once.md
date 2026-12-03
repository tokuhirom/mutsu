# A multi candidate's dying `where` runs once per call

A `where` clause on a multi candidate that died ran three times in one call,
where rakudo runs it once. The VM's call path resolved the multi to look for a
compiled candidate, dropped the error that resolution raised, and let the
interpreter resolve the call again, sometimes twice. A trivial `proto` took the
same detour. A `where` with side effects (a counter, a log, I/O) repeated them.

The first resolution's error is now carried along and raised where the call
would have resolved again, both for a plain multi and for a trivial `proto`,
so the `where` runs once per call and its exception escapes once (#20035).
Two older eager evaluations remain: a tied candidate's `where` after the
winner, and the candidates `nextsame` may reach. They are tracked in #20064.

# A BEGIN reaches a `my enum` with literal values

A `my enum` whose values are literal integers or strings is now made at
parse time, so a later parse-time `BEGIN` of its scope reaches its type and
its values, as on rakudo (`sub f { my enum E (a => 3, "b"); BEGIN say b.value }`;
ADR-20414, #20166). Before, only an auto-numbered one was made. The
numbering of an enum's values (an explicit value, then a count on from it:
an integer plus one, a string with its last character incremented) is now
one helper, `EnumAutoValues`. Both the run-time registration and the
parse-time one use it, so they give the enum the same values. An enum that
mixes integers and strings is still left to the run, which reports the
error.

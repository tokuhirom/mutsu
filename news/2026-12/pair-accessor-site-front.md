# A Pair's `.key` / `.value` skips the mutating-call wrapper

`JSON::Fast`'s `jsonify` reads `.key` and `.value` of the topic Pair for every
hash entry it writes. The topic is a variable, so each read compiles to
`CallMethodMut`. The Pair accessor lane already answered these calls from the
Pair's built-in row. It ran only from deep inside the full mutating-call path,
though: after the receiver-writeback wrapper (two by-name env walks for `$_`,
before and after the call, plus the attribute prologue and epilogue) and after
the named-op probes. That came to about 3.8k instructions for a lane that
costs about 1.2k.

The lane only reads the Pair it pops: it rebinds no variable and runs no
callee. It now runs in front of the wrapper, under the same guards as the
method-site lane (no pending rw writeback or local update, and the site's
static verdict, which rules out an `@!`/`%!` attribute receiver). The lane
also stopped asking `user_shadows_builtin` after its own augment probe, since
for a plain built-in receiver the two are the same question.

`bench-json-fast-encode+jit` under `scripts/bench-det.sh`, release builds:
300,211,922 → 294,087,121 instructions (−2.04%).

# A Uni form parameter skips the type-table lookups

A parameter typed by a core codepoint-store type (`Uni:D \codes`, `NFD:D`)
checks its argument without the general type resolution: a bare `Uni` is
accepted by its own type. That shortcut still asked the known-type list and
the core type catalogue to confirm the constraint was a core type, on every
call, though for the five core names (`Uni`, `NFC`, `NFD`, `NFKC`, `NFKD`)
the answer is always yes. JSON::Fast's `unjsonify-string` takes such a
parameter, so a 3000-document decode asked them about 670,000 times, at
roughly 230 instructions a time.

The five core names now skip those two lookups; any other name (a user
subclass of `Uni`) still takes them. `bench-json-fast-decode@net+jit` drops
from 953.5M to 937.6M instructions (−1.7%). Pinned by
`t/routines/signature/uni-param-type-check.t`.

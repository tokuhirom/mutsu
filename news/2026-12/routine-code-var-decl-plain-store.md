# A routine's `my &c = ...` takes the plain lexical store

A `my &c = -> { ... }` declaration inside a routine mirrored its value into the
env through the general by-name writer. That writer interns the name, probes
the compunit, `our`, process-dynamic and `Main::` aliases, and publishes
through the shared-variable store. None of those apply to a routine's own
fresh code lexical, so the declaration now takes the one-Symbol insert that a
plain `my $x` declaration already uses. The readonly bookkeeping of the same
declaration also stopped interning the sigil-stripped name.

That bookkeeping had a bug: it cleared the readonly mark under the bare name,
so `sub f($c) { my &c = -> { 1 }; $c = 5 }` let the assignment to the
parameter `$c` through. Rakudo dies with "Cannot assign to a readonly variable
or a value", and mutsu does too now. A code variable's mark lives under its
`&c` key only (#18414), which is the key the declaration clears.

Measured with callgrind on a release build (slope over 2,000 to 12,000 calls,
#20479's shapes, loop included):

| body | before | after |
| --- | ---: | ---: |
| `my &c = -> { 1 }; $n + 1` | 18,721 | 16,118 |
| `my &c = -> { $n }; $n + 1` | 20,114 | 17,443 |

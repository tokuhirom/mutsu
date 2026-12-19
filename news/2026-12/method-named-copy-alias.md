# Named `is copy` parameters and named aliases take the fast path

Methods with named `is copy` parameters (`:@point is copy`, `:$jacobian is copy`) or a named
alias (`Bool:D :fb(:$functional-bounds) = False`) now bind on the fast binders and the lean
frame instead of the general binder. Each call still gets its own copy. An argument under either
name of an alias binds both, and only unknown keys land in `%_`.

Per call (callgrind):

| signature | before (Ir) | after (Ir) |
|---|---:|---:|
| `(:@point is copy, :$jacobian is copy)` | 42k | 9.9k |
| `(Bool:D :fb(:$functional-bounds) = False)` | 27.5k | 11.9k |
| Math::NIntegrate's `transform` signature, `%(...)` body | 80k | 47k |

One trapezoidal integral with Math::NIntegrate spends 6.7% fewer instructions after the module
is loaded (#22727).

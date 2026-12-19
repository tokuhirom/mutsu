# Method calls with named variable and container arguments take the fast path

A method call that passes a variable by name (`:$jacobian`, `context => $t`) or a container
(`:@point`, `:%opts`) no longer goes through the general binder on every call. Such calls now
record and replay their call plan, as positional calls already did. A variable's container and a
typed array are part of the plan's key, so each kind of argument gets its own plan. A plain named
`@x`/`%x` parameter is bound to the caller's `Array`/`Hash` itself, as a plain positional one is,
so a `.push` or a store through it still reaches the caller. Methods with such parameters run on
the lean frame.

Per call (callgrind):

| call | before (Ir) | after (Ir) |
|---|---:|---:|
| `$t.b(:@point, :$jacobian)` | 40k | 9.9k |
| `$t.b4(context => $t)` | 18.9k | 7.8k |
| `$t.a(:@point, :$jacobian, context => $t, :!functional-bounds)` | 63k | 17.4k |

This is Math::NIntegrate's `transform` call shape (#22727).

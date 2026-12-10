# A nested BEGIN calls a scope's `our sub` through `GLOBAL::` at parse time

A `BEGIN` nested in a routine or block can call an `our sub` of a scope around
it through `GLOBAL::` (`GLOBAL::helper()`). Such a `BEGIN` now runs when the
parser reaches it, as on rakudo, which installs the `our sub` in `GLOBAL` at
that point (#20166, ADR-20414 B1). Before this, a pseudo-package qualifier made
the closedness scan treat the body as reflective. The `BEGIN` then stayed in
the BEGIN-time prologue, and under ADR-20786 every later nested `BEGIN` stayed
with it.

```raku
my $v;
sub f { our sub helper { 'g' }; BEGIN $v = GLOBAL::helper() }
say $v;   # g
```

The scan now reads the call as a plain call of the scope sub, and the loader
installs that sub for the run as it does for a plain call. This applies only
when the `our sub` is the innermost declaration of its name. If a nearer scope
binds the name lexically (`my sub helper`), `GLOBAL::` skips that binding, and
the `BEGIN` keeps its place in the prologue.

In `t/control/begin-prologue-inner-calls.t` the first kept `BEGIN` is now the
`MY::`-qualified call.

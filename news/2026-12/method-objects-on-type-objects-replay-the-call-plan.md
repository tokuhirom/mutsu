# A method object called on a type object replays the call plan

`&m = C.^lookup('m'); m(C, $x)`, `C.$m($x)` and `.assuming(C)` resolved the
method by name through the MRO on every call, although the same call on an
instance replayed its method-call plan. The plan now takes a user class's type
object too, keyed apart from an instance, so both cost the same
([#23852](https://github.com/tokuhirom/mutsu/issues/23852)). This is how Anton
Antonov's Find-clusters benchmark calls its distance function. A method object
primed with `.assuming` also skips the instance probes in front of `CALL-ME`.

A qualified call on a type object (`C.C::m`, and a method object that falls back
to it) now checks the invocant when it picks a candidate: of `m(C:D:)` and
`m(C:U:)` it runs the `:U` one instead of dying with
`X::Parameter::InvalidConcreteness`. When none of an ancestor's candidates
accepts the call it raises `X::Multi::NoMatch`, or reaches the built-in method,
instead of calling the override that made the call.

# Method calls with Array/Hash arguments take the planned lean frame

A method called with an `Array` or `Hash` argument used to run the general
dispatch tail on every call: the method-call plan refused any `Array`/`Hash`
argument, the lean frame refused any `@x`/`%x` parameter, and a container
passed into a `$x` parameter was sent to the slow binder.

Now an untyped `Array`/`Hash` argument (not shaped, not an object hash) gets
a lane key and a plan, and the lean frame binds a plain `@x`/`%x` parameter to
the caller's container, as the fast binder already did. A `$x` parameter that
receives such a container binds it as it is, since every mutation through the
parameter already reaches the caller's container. A typed container
(`my Int %h`) still takes the general binder, which keeps its element type.

On the release build (callgrind, per call): `$o.m(%h)` with
`method m(%h) is raw { self }` went from 21.0k to 13.0k instructions, and a
method that relays `%h` to a private method from 41.7k to 24.9k. Found while
profiling AttrX::Mooish's `Lazy.new` (#15688).

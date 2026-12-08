# An enum member read under its class's short name

In `unit module My::U; class Debug { enum < DEBUG INFO >; our sub show() { Debug::DEBUG } }`,
`Debug` is the short name of `My::U::Debug`. When `show` was called from a
third unit that does not bind `Debug`, the read failed with
`Could not find symbol '&DEBUG' in 'GLOBAL::Debug'`. The bare `Debug` and
`$Debug::var` already resolved through the running routine's package; a
qualified bareword now does too. Its leading short name is resolved there,
and the member is read under the real name (#20504).

Getopt::Advance's `Debug::debug` is this shape: its option-building tests
died before their first test.

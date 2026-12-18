# Passing `$_` to a method no longer rebuilds the call's source list each time

A method call that passes the loop topic (`for @xs { $obj.m($_) }`) built a fresh list of the
argument source names on every call, minus the readonly topic, and freed it again when the
method frame started. That list depends only on the call site, so it is now built once and
shared. The lean method frame also stops re-interning the owner class's name on every call to
look up its class-body variables. Together this saves 600-700 instructions per call of a method
called with `$_` (11.7-12.5k down to 11.1-11.8k) and about 200 otherwise (#18267).

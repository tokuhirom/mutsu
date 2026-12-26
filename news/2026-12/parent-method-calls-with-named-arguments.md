# Calling a parent's method with named arguments is faster

`self.Parent::copy($from, :$clone)` used to resolve `Parent::copy` from
scratch on every call as soon as one argument was named, came from a variable
of the caller or was an array or hash. Such a call now replays the method it
found last time, as a call with plain values already did.

A named parameter with more than two names, `:deep(:deep-copy(:$clone))`, no
longer keeps its method off the short call path either.

Also, `$obj.m(%h{$key})` in a hot method keeps running as compiled code in a
program that has loaded a method with an `is rw` or `is raw` parameter (every
program that uses JSON::Fast has): only a call whose method binds that very
argument's container leaves it.

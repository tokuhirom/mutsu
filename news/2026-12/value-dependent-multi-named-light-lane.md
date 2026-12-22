# A value-dependent multi with named parameters skips the generic dispatch

A `multi` whose candidates read a value (`UInt:D $n`, an inline `where`) and
also take named parameters now reuses its dispatch plan on the light call path,
as the same family without named parameters already did. The plan's value checks
still pick the winner on every call. This covers a passed, renamed
(`UInt:D :degree(:$d)!`) or omitted named argument, and a `{*}` proto with
named parameters or a trailing `|` (#22600).

The plan no longer ranks a candidate that the argument types have already ruled
out, which cost about 3,400 instructions per call.

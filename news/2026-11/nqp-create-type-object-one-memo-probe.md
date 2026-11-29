# `nqp::create` of a type object is one memo probe

`nqp::create(NFD)` is how JSON::Fast's `parse-string-slow` and
`unjsonify-string` start every escaped or non-word string, so a decode calls
it twice per such string. The call already memoized a type's allocation kind,
but before asking the memo it ran the checks for every other operand shape:
the raw-collection test resolved the type's symbol to its text to compare it
with the BOOT names, and the kind lookup resolved it again.

A type object now takes its own path. It checks for an uninstantiable class,
then asks the per-type memo, which also answers the BOOT test
(`CreateKind::Boot`). The order of the decisions is unchanged.

`bench-json-fast-decode` under callgrind: 815,491,329 to 808,817,305
instructions (-0.82%). `nqp_create`'s own cost fell by two thirds.

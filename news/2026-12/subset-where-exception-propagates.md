# An exception from a subset's `where` propagates out of the type check

An exception thrown by a `subset`'s `where` predicate used to be read as
"the value does not match": multi dispatch reported `Cannot resolve caller`,
parameter binding a constraint type-check failure, smartmatch `False` and
assignment `Type check failed in assignment`. Rakudo lets the exception
propagate out of every one of those checks, and Colorizable relies on it to
report `Value (ablue) must be a valid color` from its `colorize` multis.

The type check now has a fallible form, `type_matches_value_checked`, which
raises the exception the predicate recorded. Parameter binding (the general
binder, the fast method binder and the TRIR binder), multi dispatch (the
simple positional path, the dispatch program and the general walk),
smartmatch against a subset and scalar assignment check through it. A `fail`
in the predicate's block throws, as it has no routine to return a `Failure`
from; a predicate that *returns* a `Failure` is just a non-match.

The TRIR binder used to run the predicate, decline on the swallowed error and
let the general binder run it a second time, so a `CATCH` saw the exception
twice (the `You planned 3 tests, but ran 9` of `throws-like`). It now raises
the exception itself.

Element, attribute, return-value and constructor type checks still read the
exception as a mismatch; that is tracked separately.

# A typed declaration skips the full type match for an exact instance of its class

Every execution of `my Point $p = $!pt` inside a method ran the full type
match: it re-checked that the name `Point` still means that class, then built
the instance-check memo key and probed the memo, about 3K instructions in all.
The declaration's check had already confirmed, from its per-site memo, that the
plain constraint names its own registered class. Now an instance of exactly
that class is accepted on the spot. Subclass instances, other values, subsets,
lexical classes that shadow the name, and classes whose metaclass configures
its own type check still take the full match.

A method whose body is `my Point $p = $!pt; 1` goes from 21.2K to 18.2K
instructions per call (release, callgrind slope over 2,000 vs 12,000 calls).
The same method without the type costs 10.5K. The rest of the gap is the
declaration's record write and the typed store, both ADR-21148 §2.2 work.

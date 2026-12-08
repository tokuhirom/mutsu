# Pointy blocks with parameters share the enclosing `$/`

A pointy block that takes parameters (`-> $x { ... }`, and `-> { ... }` built as a routine literal) and a WhateverCode were
built without capturing the enclosing scope's `$/`, so a match made inside one
(`$f(1)` where `$f = -> $x { "foo" ~~ /o+/ }`) left the caller's `$/` untouched.
Only parameterless blocks shared it. Both are blocks, not routines, so they now
share their lexical scope's `$/` like any other block; subs still keep their
own. This fixes roast `S02-types/whatever.t` test 117.

# A type-alias constant no longer holds later BEGINs in the prologue

A `constant` whose initializer is a bare type name (`constant S = C`) is a
type alias. The compiler resolves it, and nothing runs for it. The prologue
effect scan exempted only a literal initializer, though, so such a constant
counted as an effect. It then held every later `BEGIN` and computed constant
of the unit in the BEGIN-time prologue:

```raku
class C { constant S = C; method s { S } }
my @a = 1, 2;
sub i { constant M = @a.elems; M }
say i();   # 0 on rakudo (M is computed at parse time); mutsu said 2
```

`prologue_effects` now also exempts a bareword initializer that names a type
the parse knows: a core type, a type the unit declared, or a package whose
body is being parsed. A bareword that may be a call (`constant F = foo`) still
counts. Closes #20617.

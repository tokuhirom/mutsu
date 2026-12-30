# `callsame` in a block that another method runs

Every method call has a dispatcher of its own, and `callsame`, `callwith`,
`nextsame`, `nextwith`, `nextcallee` and `lastcall` go by the innermost one. A
block handed to `.map` runs inside `.map`, which has nothing to go on to, so
`callwith` there is `Nil`:

```raku
class A { method m($x) { "A$x" } }
class B is A { method m($x) { (1, 2).map({ callwith($_) }).List } }
say B.new.m(5);    # (Nil Nil), was (A1 Nil)
```

mutsu went by the enclosing method instead, and the first call used its chain
up. The same holds for a `for` whose values are wanted (`do for`), `start`,
`react`, `s///`, code in a regex, `$x.&{ ... }`, and the routine forms
`first`, `sort`, `min` and so on. A plain `for` statement and a block called
directly are part of the method, as before. To use the next method in such a
block, take it first: `my &next = nextcallee;`
([#25550](https://github.com/tokuhirom/mutsu/issues/25550)).

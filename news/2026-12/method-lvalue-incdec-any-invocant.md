# `++` and `--` on an `is rw` accessor work for any invocant

`$obj.count++` worked, but `++` and `--` on an `is rw` accessor whose invocant
was not a variable died with `Cannot resolve caller postfix:<++>(Int:D) ...
require mutable arguments` (#19915). That covered a call result (`gk().count++`),
a subscript (`@a[0].count++`), and the method object a lookup returns
(`C.^find_method("m").count++`, where a role with an `is rw` attribute was mixed
into the method). `+=` on the same targets already worked.

```raku
role R { has $.c is rw = 0 }
class C { method m {} }
C.^find_method("m") does R;
C.^find_method("m").c++;
say C.^find_method("m").c;    # 1
```

The four increment and decrement forms (prefix and postfix `++` and `--`) now
share one path. They read the accessor, update a temporary, and write it back
through the accessor, the same writeback `+=` uses. A variable or type-object
invocant is read again by name. Any other invocant is evaluated once into a
temporary that both the read and the write use, so `gk().count++` calls `gk`
once, as on rakudo.

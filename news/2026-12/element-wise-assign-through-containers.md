# Element-wise assignment writes through any left side

`»+=»`, `X+=`, `Z=` and the other element-wise assignments wrote their results
back only when the left side was a plain variable or a slice of one. They now
store through the containers the left side denotes, as Rakudo does:

```raku
my @a = 1, 2, 3;
@a.values »+=» 1;          # [2 3 4]
@a.grep(* > 2) X= 0;       # [2 0 0]
$obj.items Z+= 10, 20;     # updates the attribute
```

The left side is evaluated once, a typed element rejects a value of another
type, and a left element that is no container (`(1, 2) X+= 1`) dies with
`Cannot modify an immutable Int (1)` instead of being ignored.

A slice bound to a name keeps the containers of missing elements, so
`my \x = @a[0, 2]; x[1] = 5` creates the element instead of losing the store.

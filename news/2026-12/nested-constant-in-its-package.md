# A nested `constant` reaches its package

A `constant` that hides an outer one of the same name is now stored in the
package too, as in Rakudo. The name keeps meaning the constant of its scope
(#25029):

```raku
constant c = 1;
{ constant c = 2 }
say c;         # 1
say OUR::c;    # 2, was 1
```

A module's constant is also found by its full name when the file has a
constant of the same name (`constant c = 1; module M { constant c = 2 }`,
`M::c`); it was `Any`.

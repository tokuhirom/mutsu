# Text methods read an `is Hash` or `is Array` object as its elements

`Cool`'s text methods and a regex took an object of a class that derives from
`Hash` or `Array` by its default name, not by its elements:

```raku
my class H is Hash { }
my $h = H.new;
$h<a> = 1;
say $h.chars;      # 3 (was 5, the length of "H<19>")
say $h ~~ /a/;     # ｢a｣ (was Nil)
```

Also as in Rakudo now:

- `G.parse(12).orig` is the `Int` that was parsed, also in an action and in the
  nested matches. `.target` is its text.
- A list in a `$` variable stays one item through a supply: `supply { emit
  $list }.list` and `Supply.from-list($list)`. `Channel.send` hands over the list
  itself.
- A class made with `Metamodel::ClassHOW.new_type` has no accessor for a named
  argument that `.new` got and the class does not declare.
- `.^add_role` works on a role made with `Metamodel::ParametricRoleHOW.new_type`.
- `.classify` refuses an `Iterable` object whose `is-lazy` is true.
- An error about an element of `my int8 @a` speaks of an "int array".

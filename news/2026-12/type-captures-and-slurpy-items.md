# Type captures on every call, and list items of `**@a`

Differences from Rakudo that RakuLaws found (#24491):

- `method m(::T $x) { T }` answered the captured type on the first call only.
  From the second call on a new object, `T` was no type (also through `::T $:`
  and a parameter typed `T`). A pointy block in a variable, `my &p = -> ::T $x { T }`,
  did not compile ("Undeclared routine: T").
- The elements of a `**@a` and of a `+@a` are items, as those of any Array:
  `sub f(**@a) { my @x = @a[0]; @x.elems }` is 1 for `f((1, 2))`, and
  `@a[0].raku` is `$(1, 2)`.
- `temp $*X` after a block that declared a `$*X` of its own lost the variable:
  `{ my $*CWD = $p }; { temp $*CWD = $q }` left `$*CWD` undefined.
- `sprintf` and `printf`, as routines and on a handle, take a format that is a
  Junction of Junctions.
- `.need` of `CompUnit::Repository::FileSystem` and `::Installation` asks the
  next repository for a module it does not hold, and throws
  `X::CompUnit::UnsatisfiedDependency` when there is none.
- `EVAL('my package P { }')` answers a package: its `.HOW` said `ClassHOW`.
- `%h<a>:v` and `@a[0]:v` answer the value and not the element's container:
  a store there is refused also after a `:kv` had handed the container out,
  and `my @x = %h<a>:v` takes the elements of an array the hash holds.

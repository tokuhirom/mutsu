# More rows of rakudo's own tests: BEGIN, roles and ranges

Programs from rakudo's `t/02-rakudo` that mutsu answered differently (#25133):

- A method or routine that a `BEGIN` hands out (`my $m = BEGIN method () { @!l }`, `BEGIN $c = &f.clone`) sees the attributes and variables of the block that runs, not those of the parse.
- `EVAL('BEGIN my int $foo = 5')` answers the variable.
- `A.^find_method('p')`, where `p` comes from a role, can be called on an object of another class.
- `.int-bounds` works on a range with an end that does `Real`.
- A trait of an attribute or method of a role can add a method with `$*PACKAGE.^add_method`.
- `»[&f]» *` and `(* > 1) [xx] *.succ` are curried.
- `my @a does role { … }` is refused with "Invalid typename 'role'": the trait takes a name.
- `my %h is SetHash[T]` in a routine or role with a type capture has the captured type.
- A routine with a native integer return type answers the address of a C pointer object.

# A forgotten sigil is an error in more places

`my $foo; foo = 6` assigned to `$foo`; it is now refused at compile time with
Rakudo's "Preceding context expects a term, but found infix = instead." The bare
name of an `our $foo`, a `constant $foo`, a `my @foo` (`foo.elems`, `foo[0] = 1`)
or a parameter `$foo` (`return foo`, `"{foo}"`) is an undeclared routine, as that
of a `my $foo` already was. `\foo`, `constant foo` and `&foo` still declare the
bare word.

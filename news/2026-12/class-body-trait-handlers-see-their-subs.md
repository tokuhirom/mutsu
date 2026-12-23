# A trait handler in a class body finds the subs declared before the trait

`class M { multi sub trait_mod:<is>(Attribute $a, :$spec!) { helper() }; sub helper { }; has $.x is spec }`
died with "Undeclared routine: helper" since compile-time code stopped seeing
routines declared further down (#9927). A class body's `sub` was hoisted once by
the body and again by its own chunk, but marked as reached only once, so it
stayed hidden from trait handlers and `BEGIN` code for the rest of the program.
Its chunk no longer hoists it again, and a class body that dies midway drops its
records.

That stopped `META6` from loading, and with it `Test::META` and 89 REA
distributions that test their metadata; `Getopt::Long` and `Trait::Traced`
failed the same way (#23120 to #23139).

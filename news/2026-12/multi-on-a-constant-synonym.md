# A `multi` can join a routine through a constant synonym

A `multi` declared on a synonym of a multi (`constant &baz = &bar; multi sub
baz(Str $a) { ... }`) joins the family both names share, as on Rakudo. It used
to die with "Redeclaration of routine 'baz'". A `trait_mod:<is>` declared below
a declaration no longer handles that declaration's traits: the program is
refused while it compiles, with "Can't use unknown trait"
(#24012, #23411).

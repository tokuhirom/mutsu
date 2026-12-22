# A mixin's attribute holds the object it was given

`my $x = []; (1 but R($x)).a` answered a copy of `$x`, so a `push` through the
accessor was lost, and `$o.a<k> = 1` on a read-only `$.a` died (#23067). The
runtime's own copies of a mixin while composing it used the same deep copy as
`.clone`. Both are now shallow, as in Rakudo: the arrays, hashes and objects
are shared, and each copy has its own scalar slots.

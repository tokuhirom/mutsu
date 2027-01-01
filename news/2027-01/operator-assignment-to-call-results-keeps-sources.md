# `f() += 5` leaves the array alone that a Scalar took by assignment

After `my $s = @a; sub g is raw { $s }`, `g() += 5` changes `$s` only; it
replaced `@a` as well. `@$r [&add]= 5` stores its result again, and
`$x minmax= 1, 7` takes the whole list.

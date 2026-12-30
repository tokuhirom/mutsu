# The topic of `given` and `with` used as a value

- `.++ with $r` as the value of a `.map` block, in a loop over values or in a block called with a value failed with "Cannot resolve caller postfix:<++>"; it now changes `$r`. `do given` also reaches a sigilless variable, a declared one, an `is rw` accessor and a nested element.
- `do given 5 { $_ = 7 }` is refused, as `given 5 { $_ = 7 }` is, and `given do { 5 } <-> $x { }` dies with X::Parameter::RW.
- `for $y.item { $_ = 3 }` writes to `$y`, and a closure in `given do { $y } { ... }` writes to the variable the block answers.
- `(1 ?? @a[0, 1] !! 3)>>++` steps the elements of the branch it chooses.

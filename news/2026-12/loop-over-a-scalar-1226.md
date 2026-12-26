# A loop over `$s` binds the Scalar, whatever it holds

- `my $s = (1, 2); for $s -> \e { e = 3 }` stores in `$s`, as it did when `$s`
  held an Array or a single value. So do `$_ = 3 for $s`, `<->`, `is rw` and
  `for $s, 4 -> \e`. `for x`, where `x` is a sigilless name of a Scalar,
  iterates that one container (#24488).
- `my \y := $_` binds the container of the topic: `given $a { my \y := $_; y = 6 }`
  changes `$a` (#24488).
- `state \x = $s` binds the Scalar of `$s`, and `state \x = [1, 2]` the Array.
- `my \x = $[1, 2]; x = 3` dies: the Scalar of `$[...]` is read-only.
- An `is rw` attribute that a mixed-in role brings (`my $o = 5 but R`) answers
  its container: `my $z := $o.a; $z = 9` and `g($o.a)` for an `is rw` parameter
  store in the object (#24496).

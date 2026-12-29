# Attributes bound to a value

- `$!y := $v` with a parameter, a List, an Array or a hash leaves the attribute without a
  container for every method of the object. `$!y = 9` was refused only in the method that made the
  bind; another method, a block, `given $!y { $_ = 9 }`, `for $!y { $_ = 9 }` and `.=` replaced the
  value.
- `$d.y = 9` through an `is rw` accessor assigns the Array the attribute is bound to.
- `$d.y++` creates the element when the attribute is bound to a missing one (`$!y := %h<new>`).
- `for $d.y { }` iterates a Range that was bound from a parameter.

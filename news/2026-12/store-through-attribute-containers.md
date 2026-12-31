# Stores into attributes that hold a container are fast again

- An attribute gets a container the first time one is asked for: by a method
  that answers `($!w, $!h)`, an `is rw` accessor, a `:=`. From then on every
  `$!w = v`, `$!w++` or `$!w max= v` of that object left the compiled method and
  took about five times as long. The store now goes straight into the container.
- `self.w min self.v` and the other operators on two accessors, in a class that
  has a method writing `$!w`, and `eq`/`lt` of numbers stay in the compiled
  method as well.

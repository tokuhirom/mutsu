# Two ordinary kinds of method now stay compiled

- A method whose value is one of its parameters (`method pick($a, $b, $f) { $f ?? $a !! $b }`)
  used to be given up by the specializing tier after a few calls.
- A small arithmetic method (`method calc($p, $q) { $p * $q + $q }`) called with
  numbers its integer kernel does not take, such as a `Rat`, ran interpreted from
  then on. The specializing tier takes it over now.

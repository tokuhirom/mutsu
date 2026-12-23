# A pair can be assigned to an accessor

- `$c.attr = "x" => 2` assigns the pair. A key that was not a bare word took
  the assignment as its own, so the attribute held `"x"` (#23383).

# `cache`, `val`, `min`, `zip` and the junctions answer the values rakudo does

`any($array, 9)` and `$array | 9` hold the array itself, not `$[...]`.
`cache(1, 2)` answers an Array and reads an endless Seq as far as it is asked
to. `val` reads every argument (`val('3', '4')`) and returns a value that is no
string as it is; it used to turn a hash into a string. `min((3, 1), 9)` and
`max` answer a list as one item. A `Slip` gives `zip`, `cross`, `roundrobin`,
`set`, `bag`, `mix` and `sum` its elements; `sum(slip(3, 1, 2))` was 3. 169 more
cells of the argument matrix agree with rakudo; 76 of 2,658 are left (ADR-23782,
#23782).

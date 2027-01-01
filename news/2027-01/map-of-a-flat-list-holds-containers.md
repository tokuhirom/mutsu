# The values of a Map built from a flat list are containers

`Map.new("k", $x)`, `@list.Map` and `my %m is Map = "k", $x` now hold containers
where Rakudo's do (#25961):

- `Map.new` and `.Map` of a flat list give each value a container of its own, so
  `%m<k> = 9` stores into the Map, and `$x` keeps its value. `Map.new("k", 5)`,
  with no container and no list among its arguments, still holds the bare 5.
- `my %m is Map = "k", $x` and `my %m is Map = @pairs` hold the containers of the
  list: `%m<k> = 9` writes `$x`, or the element of the array.
- `%m{1}.VAR` and `%m<1>.VAR` find the container of the entry `"1"`.
- `Hash.new("k", $array)` and `Map.new($array)` no longer take apart an array that
  a scalar holds.

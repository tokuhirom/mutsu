# A `.map` block's local variable tail is a container

A block hands back the container its last statement names: `-> { my $x = 3; $x }()` returns
`$x`'s Scalar, in rakudo and in mutsu. The inline `.map`/`.grep` loop recompiles the block body,
and that recompile treated only a subscript tail as a container. So
`.map(-> $k { my $x = 3; $x })[0].VAR` read `Int` where rakudo reads `Scalar` (#17094).

The recompile now also hands out the container of a plain `my` scalar the block declares at its
top level. Each call declares a fresh one, so the elements of the chunk the loop collects are
distinct. A `state`, `our`, dynamic or bound variable is shared across calls and stays a value.
An outer variable stays a value there: the loop evaluates several elements before they are
stored, and collecting the same outer container would turn `{ $acc += $_; $acc }` into a list of
final sums. A plain value parameter (`-> $k { $k }`) stays a value too. Giving it its own
read-only container is a binder change that #17134 tracks.

`t/collections/transform/map-block-local-var-tail-container.t` pins it, checked against rakudo.

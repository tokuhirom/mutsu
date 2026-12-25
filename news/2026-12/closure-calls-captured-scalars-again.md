# Closures that read or set an outer variable are cheap to call again

Calling a closure held in a variable whose body is `{ $k }` or `{ $k = $x }`,
`$k` being a variable of the surrounding routine, had fallen back to the full
call when the compiler started to resolve such variables ahead of time. These
bodies, and ones that end in a list, an array or a hash built from their
parameters (`-> $x { [$x, 1] }`), or in a type test (`$x ~~ Int`), run on the
light call now.

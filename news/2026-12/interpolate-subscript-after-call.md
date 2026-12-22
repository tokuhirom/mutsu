# A subscript after a method call interpolates in a string

`"$s.lines()[0]"`, `"$obj.config()<name>"` and `"$s.words()[0].uc()"` now interpolate the whole chain. An interpolated variable takes any postfixes as long as the chain ends in a bracketed one, but mutsu stopped at the first call's `)` and left the subscript as text (#23083).

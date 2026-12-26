# Blocks with a `\a` parameter are faster

A block such as `-> \a { a %% $k }`, which only computes with its sigilless
parameter, now takes the same light call as `-> $a { ... }`, in `.map`,
`.grep`, `.sort`, `.first` and when called through a variable. A block that
stores into `\a`, answers it or passes it on still gets the argument's
container.

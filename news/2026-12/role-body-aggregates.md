# Each composition of a role fills its own arrays and hashes

With `role R { my @a; @a.push: 1; method a { @a } }`, the second class that composed `R` found the
element of the first one in `@a`. The statements of a role body now reach the array of the
composition they run for. They are also compiled with the role instead of once more for every
composition (#23736).

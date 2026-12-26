# `{ (@a Z @b).flat.Array.push($x).join } xx $n` runs without a call frame

A block that joins lists with `Z` or `X`, asks a method call for its container
or passes a method call as an argument takes the light closure call, like the
blocks around it. `.Array` in front of `.push` (or another call that asks for
its receiver's container) and `.push(@a.tail)` go straight to their built-in
row, and `.flat` of a `Seq` looks through its rows once instead of three times.

Building one expression of Anton's Brute-force benchmark costs 75k
instructions instead of 92k (#23291, #23292, #23293).

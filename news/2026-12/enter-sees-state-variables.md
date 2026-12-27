# ENTER sees the kept value of a state variable

An `ENTER` phaser runs before the first statement of its block, and mutsu ran it before the block's `state` variables had their kept values, so what the phaser wrote was lost: `sub f { state $n = 0; ENTER $n++; $n }` answered `0` on every call. It now answers `0`, `1`, `2`, as in Rakudo. The initializer still runs at the declaration, on the first entry only, and a declaration without one keeps what `ENTER` stored.

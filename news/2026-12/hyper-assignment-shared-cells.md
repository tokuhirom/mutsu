Hyper assignments now update shared scalar targets in order. Starting
with `$x = 1`, `($x, $x) »+=» 5` leaves `$x` at 11. A variable on the
right also sees writes made by earlier pairs (#25607).

# A `do if` branch with a phaser keeps its value

`my $r = do if True { LEAVE {}; 5 }` gave `Any`: the value-position `if`
rejected any branch with a phaser and fell back to a path that lost the
branch's value. Such a branch now compiles as a value-pushing phaser block
scope, the same way a bare `do { LEAVE {}; 5 }` block does, so it yields its
value and its ENTER/LEAVE/FIRST phasers still run (#20847).

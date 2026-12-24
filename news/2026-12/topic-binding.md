# A name bound to `$_` shares its container

After `my $t := $_`, a closure or a sub that assigned to `$t`, and a loop that
did so next to a method call, left `$_` as it was. The two names now hold one
container. And after `$_ := $x`, a routine that assigned to its own `$_`
changed the caller's `$x`; it no longer does.

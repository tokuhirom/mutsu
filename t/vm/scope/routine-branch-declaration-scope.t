use Test;

# A `my` in a branch of an `if` hid an outer variable of the same name for the
# rest of the routine, which answered with the branch's value.

plan 11;

sub in-then($p)      { my $q = 1; if $p { my $q = 3 }; $q }
sub in-else($p)      { my $q = 1; if $p { } else { my $q = 3 }; $q }
sub in-elsif($p)     { my $q = 1; if $p == 1 { } elsif $p == 2 { my $q = 3 }; $q }
sub in-unless($p)    { my $q = 1; unless $p { my $q = 3 }; $q }
sub of-param($p)     { if $p { my $p = 3 }; $p }
sub then-else($p)    { my $q = 1; my $r; if $p { my $q = 3 } else { $r = $q }; $r }
sub nested($p)       { my $q = 1; if $p { my $q = 2; if $p { my $q = 3 }; $p.sink; $q++ }; $q }
sub native(int $p)   { my int $q = 1; if $p { my int $q = 3; $q = $q + 1 }; $q }
sub written($p)      { my $q = 1; if $p { my $q = 3 }; $q = $q + 1; $q }
sub modifier($p)     { my $q = 3 if $p; $q }
sub condition($p)    { if (my $q = $p) { my $r = 3 }; $q }

# Called by name: only such a call runs the typed form of the routine.

is in-then(1), 1, 'the then branch';
is in-else(0), 1, 'the else branch';
is in-elsif(2), 1, 'an elsif branch';
is in-unless(0), 1, 'unless';
is of-param(1), 1, 'a parameter of the same name';
is then-else(0), 1, 'a declaration in the then branch and a read in the else one';
is nested(1), 1, 'nested branches';
is native(1), 1, 'a native variable';
is written(1), 2, 'a write after the branch';
is modifier(1), 3, 'a statement modifier declares in the enclosing scope';
is condition(5), 5, 'so does the condition';

use Test;

# A plain sub of a block hides the `multi` candidates around it inside the
# block only, and not for a routine declared beside the block.

plan 9;

# Each case is a program of its own: the routines are the unit's.
sub prints($code, $expected, $name) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close), $expected, $name;
}

my $multi = 'multi q(Int $a) { "oi" }; multi q() { "o0" }; sub useq { q() }; ';

prints $multi ~ '{ our sub q { "b" }; print useq(), q() }; print useq(), q(), q(1), &OUR::q()',
    'o0bo0o0oib', 'an our sub of a block';
prints $multi ~ '{ my $x = "b"; my sub q { $x }; print useq(), q() }; print useq(), q(), q(1)',
    'o0bo0o0oi', 'a my sub of a block';
prints $multi ~ 'for ^3 { our sub q { "b" }; print useq(), q() }; print useq(), q(1)',
    'o0bo0bo0bo0oi', 'a loop';
prints $multi ~ '{ my $x = "b"; my sub q { $x }; { my $y = "c"; my sub q { $y }; print useq(), q() }; print useq(), q() }; print useq()',
    'o0co0bo0', 'a block in a block';
prints $multi ~ '{ my $x = "b"; my sub q { $x }; die "x"; CATCH { default { print useq() } } }; print useq(), q(1)',
    'o0o0oi', 'a block that dies';

prints $multi ~ 'for 1..2 { my &k = our sub q { "b" }; print k() }; print q(), &q(), q(1)',
    'bbo0o0oi', 'a sub declared in an expression of a for';
prints 'sub q { "o" }; for 1..2 { my &k = my sub q { "b" }; print k() }; print q(), &q()',
    'bboo', 'a my sub there';
prints 'sub q { "o" }; my $i = 0; while $i++ < 2 { my &k = our sub q { "b" }; print k() }; print q(), &q()',
    'bboo', 'in a while';
prints 'sub q { "o" }; loop (my $i = 0; $i < 2; $i++) { my &k = my sub q { "b" }; print k() }; print q(), &q()',
    'bboo', 'in a loop';

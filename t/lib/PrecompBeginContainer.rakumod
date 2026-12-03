# Fixture for t/modules/compunit/precompiled-begin-shares-mainline-container.t
# (#20021): a module mainline whose BEGIN-time values hold its scalars'
# containers (ADR-19885).
unit module PrecompBeginContainer;

my $x = 1; my $r := BEGIN { $x }; $x = 9;
my $u = 1; my @l = BEGIN { [\($u), 3] }; $u = 5;
my $z = 2; my $c = BEGIN { \($z) }; $z = 7;

our sub probe() { ($r, @l[0][0], $c[0]).join(",") }

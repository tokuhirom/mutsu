use Test;

plan 7;

# A `BEGIN` in a block or a routine runs at parse time when the routines it
# calls are ones the parse can install for its run (ADR-20414): a `sub` of a
# scope around it may close over that scope's variables, which it then reads
# and writes as the `BEGIN` does; and a routine the unit declares shadows a
# core one of its name.

my $at-begin;
{
    my $n;
    sub bump { $n++ }
    BEGIN { bump; bump }
    BEGIN $at-begin = $n;
    is $n, 2, 'the block reads what the BEGINs left';
}
is $at-begin, 2, 'a scope sub writes its scope variable at BEGIN time';

{
    my @a;
    sub add($v) { @a.push: $v }
    BEGIN { add 1; add 2 }
    is @a, [1, 2], 'a scope sub pushes onto its scope array';
}

my $closed;
sub closes-over { my $x; BEGIN $x = 5; sub get { $x }; BEGIN { $closed = get() } }
is $closed, 5, 'a scope sub named like a core routine reads its static variable';

my $u = 1;
my $seen;
{
    my $y = 3;
    sub peek { $y.raku ~ ',' ~ $u.raku }
    BEGIN $seen = peek();
}
is $seen, 'Any,Any', 'it ran at parse time: neither initializer had run';

sub uc($x) { 'mine' }
my $shadowed;
BEGIN $shadowed = uc('a');
is $shadowed, 'mine', 'a unit routine shadows the core one of its name';

my $outer;
{
    my $x = 1;
    sub outer-get { $x }
    {
        my $x = 2;
        BEGIN { $outer = outer-get().raku }
    }
}
is $outer, 'Any', 'a scope sub reads its own scope variable, not a nearer one';

# vim: expandtab shiftwidth=4

use Test;

# A `my` declaration clears what an earlier same-named declaration recorded:
# a `:=` alias, a sigilless readonly mark, an `is default(...)`. The fast
# declaration asks one bit of the name whether any of them can exist, so each
# is made here both before and after the same loop has run (#18020).

plan 16;

sub fresh($n) {
    my @r;
    for ^$n { my $x = $_; $x++; @r.push($x) }
    @r.join(',')
}
is fresh(4), '1,2,3,4', 'a plain declaration in a loop';

{
    my $src = 10;
    my $x := $src;
    $x = 11;
    is $src, 11, 'an aliased $x writes its source';
    is fresh(4), '1,2,3,4', 'another routine\'s own $x is not aliased';
    for ^2 { my $x = 5; $x++; is $x, 6, 'an inner $x is a new variable' }
    is $src, 11, 'and leaves the source alone';
}

{
    my $x is default(42) = 1;
    $x = Nil;
    is $x, 42, 'is default answers Nil';
    for ^2 { my $x = 1; $x = Nil; is $x, Any, 'an inner $x has no default' }
    $x = 1;
    $x = Nil;
    is $x, 42, 'the outer default is back after the loop';
}
is fresh(3), '1,2,3', 'a default elsewhere changes nothing';

sub term(\y) { y }
{
    my \y = 7;
    is term(3) + y, 10, 'a sigilless y beside a parameter y';
    dies-ok { y = 8 }, 'is readonly';
}
sub assigns { my $y = 1; $y = 2; $y }
is assigns(), 2, 'a scalar $y elsewhere is writable';

sub loops-again {
    my $sum = 0;
    for ^50 { my $x = $_; $x = $x + 1; $sum += $x }
    $sum
}
is loops-again(), 1275, 'the loop is right after all of them exist';

my $kept = 3;
sub rebinds { my $sum = 0; for ^3 { my $z := $kept; $z = $z + 1; $sum += $z } ; $sum }
is rebinds(), 15, 'a bound declaration in a loop still writes through';

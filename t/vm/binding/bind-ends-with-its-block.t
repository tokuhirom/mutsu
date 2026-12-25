use Test;

# A `:=` of one block says nothing about the same-named variables of a later
# block, which take the same slots: `my $x = 8` wrote the later `$y` too.

plan 9;

{ my $x = 1; my $y := $x; $y = 2; is $x, 2, 'the bind itself' }
{ my $y = 5; my $x = 8; is $y, 5, 'a later block declares both names anew'; $x = 9; is $y, 5, 'and writes them apart' }

{ my $m = 1; my \n = $m; n = 4; is $m, 4, 'a sigilless bind' }
{ my \n = 5; my $m = 8; is n, 5, 'a later sigilless value'; is $m, 8, 'and the variable' }

sub branches($first) {
    if $first { my $a = 1; my $b := $a; $b = 3; $a }
    else { my $b = 5; my $a = 8; $b }
}
is (branches(True), branches(False)).Str, '3 5', 'the branches of an if';

sub in-order {
    { my $a = 1; my $b := $a; }
    { my $a = 8; my $b = 5; $a }
}
is in-order, 8, 'the source declared first';

sub rebound {
    my @seen;
    for 1..2 -> $i {
        my $a = $i;
        my $b := $a;
        $b++;
        @seen.push: $a;
    }
    @seen
}
is-deeply rebound, [2, 3], 'each iteration binds its own pair';

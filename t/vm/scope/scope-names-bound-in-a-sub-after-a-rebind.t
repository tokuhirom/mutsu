use Test;

# `$k := $z` in a routine binds `$k` to the container `$z` is bound to at that
# moment. A later `$z := ...` gives `$z` another container and leaves `$k`
# alone; a plain `$z = ...` before it reaches both.

plan 17;

{
    my $z = 5; my $k;
    sub take-it() { $k := $z }
    take-it;
    $z = 6;
    is $k, 6, 'an assignment reaches the bound name';
    $z := 8;
    is $k, 6, 'a rebind of the source does not';
    is $z, 8, 'the source itself is rebound';
}

{
    my $z = 5; my $k;
    sub take-it() { $k := $z }
    sub rebind() { $z := 6 }
    take-it; rebind;
    is $k, 5, 'the rebind sits in another sub';
    is $z, 6, '... and is seen outside it';
}

{
    my $a = 1; my $b = 2;
    sub swap-them() { my $t := $a; $a := $b; $b := $t }
    swap-them;
    is "$a $b", '2 1', 'two variables swapped by binding in a sub';
    $a = 7;
    is "$a $b", '7 1', '... are two containers still';
}

{
    my $z = 5; my @k;
    sub take-it() { @k[0] := $z }
    take-it;
    $z = 6;
    is @k[0], 6, 'an array element shares the container';
    $z := 8;
    is @k[0], 6, '... and keeps it';
}

{
    my $z = 5; my %k;
    sub take-it() { %k<a> := $z; %k<b><c> := $z }
    take-it;
    $z = 6;
    is-deeply (%k<a>, %k<b><c>), (6, 6), 'hash elements share the container';
    $z := 8;
    is-deeply (%k<a>, %k<b><c>), (6, 6), '... and keep it';
}

{
    my $z = 5; my %k;
    sub take-it() { %k.BIND-KEY('a', $z) }
    take-it;
    $z := 8;
    is %k<a>, 5, 'BIND-KEY takes the container';
}

{
    my @z = 1, 2; my @k;
    sub take-it() { @k := @z }
    take-it;
    @z.push(3);
    is-deeply @k, [1, 2, 3], 'an array bound in a sub is shared';
    @z := [8];
    is-deeply @k, [1, 2, 3], '... and stays the same array';
}

sub outer-one() {
    my $z = 5; my $k;
    my sub take-it() { $k := $z }
    take-it;
    $z := 8;
    $k
}
is outer-one(), 5, 'the same with a sub declared in a sub';
is outer-one(), 5, '... on the second call too';

our $pkg-z = 5;
{
    my $k;
    sub take-it() { $k := $pkg-z }
    take-it;
    $pkg-z := 8;
    is $k, 5, 'the source is an `our` variable';
}

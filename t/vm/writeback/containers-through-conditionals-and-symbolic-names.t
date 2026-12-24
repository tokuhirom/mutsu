use Test;

# A conditional whose arms name variables, and a symbolic name, hand over the
# variable itself, not a copy of its value (#23488).

plan 31;

sub bump($x is rw) { $x++ }
sub raw-bump(\x) { x = x + 10 }

{
    my ($a, $b) = 1, 2;
    bump(1 ?? $a !! $b);
    is $a, 2, 'is rw parameter takes the variable the conditional chose';
    raw-bump(0 ?? $a !! $b);
    is $b, 12, 'raw parameter takes the other one';
    bump(1 ?? (0 ?? $a !! $b) !! $a);
    is $b, 13, 'nested conditional';
    my @e = 1, 2;
    bump(1 ?? @e[1] !! $a);
    is @e, '1 3', 'an element as an arm';
    class C { method m($x is rw) { $x = 'm' } }
    C.m(1 ?? $a !! $b);
    is $a, 'm', 'a method argument';
    my &c = -> $x is rw { $x = 'c' };
    c(1 ?? $a !! $b);
    is $a, 'c', 'an argument of a code variable';
    { $_ = 'block' }(1 ?? $a !! $b);
    is $a, 'block', 'the topic of a bare block';
    dies-ok { bump(0 ?? $a !! 3) }, 'a literal arm is still no container';
}

{
    my $k = 1;
    my $r := 1 ?? $k !! 3;
    $r = 5;
    is $k, 5, 'binding to a conditional';
    $_++ for (1 ?? $k !! 3);
    is $k, 6, 'for over a conditional';
    given 1 ?? $k !! 3 { $_ = 7 }
    is $k, 7, 'given a conditional';
    with 1 ?? $k !! 3 { $_ = 8 }
    is $k, 8, 'with a conditional';
    is (1 ?? $k !! 3).VAR.name, '$k', '.VAR of a conditional';
}

{
    my $k = 1;
    my $n = 'k';
    bump($::($n));
    is $k, 2, 'a symbolic name as an is rw argument';
    my $r := $::($n);
    $r = 5;
    is $k, 5, 'binding to a symbolic name';
    $_++ for $::($n);
    is $k, 6, 'for over a symbolic name';
    with $::($n) { $_ = 9 }
    is $k, 9, 'with a symbolic name';
    ($::($n) = 4)++;
    is $k, 5, 'the result of a symbolic store is the variable';
    { bump(OUTER::<$k>) }
    is $k, 6, 'an entry of OUTER:: as an is rw argument';
}

# A symbolic name that no variable has.
{
    my $n = 'no-such-variable';
    isa-ok $::($n), Failure, 'reading an unknown scalar';
    isa-ok @::($n), Failure, 'reading an unknown array';
    isa-ok %::($n), Failure, 'reading an unknown hash';
    isa-ok $::("Unknown::Package::$n"), Failure, 'reading in an unknown package';
    is ($::($n) // 'default'), 'default', '// after an unknown name';
    throws-like { $::($n) = 5 }, X::NoSuchSymbol, 'a store to an unknown scalar';
    throws-like { @::($n) = 5 }, X::NoSuchSymbol, 'a store to an unknown array';
    throws-like { "$::($n)" }, X::NoSuchSymbol, 'an unknown name in a string';
    my $unset;
    is $::('unset').^name, 'Any', 'an unset variable is no failure';
    my $nil is default(Nil);
    is $::('nil').^name, 'Nil', 'nor is one that holds Nil';
    is $::('_').^name, 'Any', 'nor is an unset topic';
    our $pkg = 3;
    is $::('OUR::pkg'), 3, 'a package variable';
}

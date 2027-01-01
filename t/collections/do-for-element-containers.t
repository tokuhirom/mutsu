use v6;
use Test;

# The list of the values of `do for` holds what the last statement of the body
# names as its container: a variable of the body, an element, the variable a
# nested block answers.

plan 35;

{
    my @p := do for 1..3 { my $x = $_ };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a declaration';
}
{
    my @p := do for 1..3 { my $x = $_; $x };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a variable of the body';
}
{
    my @p := do for 1..3 { my $x; $x = $_ };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'an assignment to it';
}
{
    my @p := do for 1..3 { my ($x, $y) = $_, 2; $x };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'one of a list declaration';
}
{
    my @p := (my $x = $_ for 1..3);
    @p[0] = 9;
    is-deeply @p.List, (9, 9, 9), 'the one variable of a statement with the modifier';
}
{
    my @p := do for 1..3 { my Int $x = $_ };
    throws-like { @p[0] = 'a' }, X::TypeCheck::Assignment, 'the container has the declared type';
}
{
    my @p := do for 1..3 { my $x = [$_]; $x };
    @p[0] = 9;
    is @p[0], 9, 'a variable that holds an Array';
}

{
    my @a = 1, 2, 3;
    my @p := do for ^3 { @a[$_] };
    @p[0] = 9;
    is-deeply @a, [9, 2, 3], 'an element of an array';
}
{
    my %h = a => 1;
    my @p := do for <a> { %h{$_} };
    @p[0] = 9;
    is %h<a>, 9, 'an element of a hash';
}
{
    my %h = a => 1;
    my @p := do for <a b> { %h{$_} // 3 };
    @p[0] = 9;
    is %h<a>, 9, 'an element with a fallback';
    is @p[1], 3, 'and the fallback';
}
{
    my @a = 1, 2, 3;
    my @p := do for ^2 { @a[$_] = 5 };
    @p[0] = 9;
    is-deeply @a, [9, 5, 3], 'an element that is assigned';
}
{
    my @a = 1, 2, 3;
    my @p := do for 1..2 { my $x := @a[1]; $x };
    @p[0] = 9;
    is-deeply @p.List, (9, 9), 'a variable bound to an element';
    is-deeply @a, [1, 9, 3], 'which is that element';
}

{
    my @p := do for 1..3 { if $_ > 1 { my $x = $_; $x } else { my $y = 7 } };
    @p[0] = 8;
    @p[1] = 9;
    is-deeply @p.List, (8, 9, 3), 'both branches of an if';
}
{
    my @p := do for 1..3 { given $_ { my $x = $_; $x } };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a given';
}
{
    my @a = 1, 2, 3;
    my @p := do for @a { with $_ { my $x = $_ } };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a with';
    is-deeply @a, [1, 2, 3], 'and the source stays as it is';
}
{
    my @p := do for 1..3 { my $x = $_; do { $x } };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a do block';
}
{
    my @p := do for 1..3 { my $x = $_; { $x } };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a bare block';
}
{
    my @p := do for 1..3 { LEAVE { 3 }; my $x = $_ };
    @p[0] = 9;
    is-deeply @p.List, (9, 2, 3), 'a body with a LEAVE';
}
{
    my @p := do for 1..3 { my $x = $_; next if $x == 2; $x };
    @p[0] = 9;
    is-deeply @p.List, (9, 3), 'a pass that is left out';
}

{
    my @seen;
    for (do for 1..3 { my $x = $_ }) { $_++; @seen.push: $_ }
    is-deeply @seen, [2, 3, 4], 'a loop over the list writes the elements';
}
{
    my @seen;
    for (do for 1..3 { my $x = $_ }) -> $y is rw { $y++; @seen.push: $y }
    is-deeply @seen, [2, 3, 4], 'also through an rw parameter';
}
{
    my @p = do for 1..3 { my $x = $_ };
    @p[0] = 9;
    is-deeply @p, [9, 2, 3], 'an array that is assigned the list has copies';
}

# One variable for all passes
{
    my @p := do for 1..3 { state $x = 0; $x = $_; $x };
    is-deeply @p.List, (3, 3, 3), 'a state variable is the same one each time';
}
{
    our $shared;
    is-deeply (do for 1..3 { our $shared = $_; $shared }).List, (3, 3, 3), 'so is an our variable';
}

# What stays a value
{
    my @a = 1, 2, 3;
    is-deeply (do for @a { if $_ { $_ } }).List, (1, 2, 3), 'the topic in an if';
    is-deeply (do for @a { with $_ { $_ } }).List, (1, 2, 3), 'the topic in a with';
    is-deeply (do for @a { given $_ { my $x = $_; $x } }).List, (1, 2, 3),
        'a copy of the topic of a given';
}
{
    my @p := do for 1..3 { if $_ { 7 } };
    dies-ok { @p[0] = 9 }, 'a literal has no container';
}
{
    is-deeply (do for 1..2 { my $x = slip($_, 5); $x }).List, (1, 5, 2, 5),
        'a variable that holds a Slip gives its elements';
}
{
    my @a = 1, 2, 3;
    my @p := do for @a -> $n { if $n > 1 { $n } };
    dies-ok { @p[0] = 9 }, 'a read-only parameter';
    is-deeply @a, [1, 2, 3], 'and nothing is written';
}
{
    my @a = 1, 2, 3;
    my @seen;
    for @a { my $z := do given $_ { $_ }; @seen.push: $z }
    is-deeply @seen, [1, 2, 3], 'a bind to a given on the topic follows the loop';
}

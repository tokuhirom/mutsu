use v6;
use Test;

# The topic of `given` / `with` where the statement is used for its value is
# the container of what it names, as for the plain statement, and a bare value
# is read-only.

plan 46;

{
    my $r = 1;
    (^2).map({ .++ with $r }).eager;
    is $r, 3, '`.++ with $r` as the value of a .map block';
    for ^2 { my $x = (.++ with $r) }
    is $r, 5, 'in a loop over values';
    my &f = { .++ with $r };
    f(1);
    is $r, 6, 'in a block called with a value';
    (^2).grep({ .++ with $r }).eager;
    is $r, 8, 'in .grep';
    for ^2 { for ^2 { my $x = (.++ with $r) }; my $y = (.++ with $r) }
    is $r, 14, 'in nested loops';
    for ^1 {
        my $x = (.++ with $r);
        dies-ok { $_++ }, 'the loop topic is read-only again after it';
    }
    my @a = 1, 2;
    (^2).map({ .++ with @a[0] }).eager;
    is-deeply @a, [3, 2], 'an element';
    sub ro($p) { for ^2 { my $x = (.++ with $p) } }
    dies-ok { ro(1) }, 'a read-only parameter stays read-only';
}
{
    sub f(\p) { my $x = (.++ with p); p }
    my $z = 1;
    is f($z), 2, 'a sigilless name bound to a variable';
    dies-ok { f(5) }, 'and to a value';
}
{
    my $x = 0;
    dies-ok { $x = do given 5 { $_ = 7 } }, 'a literal';
    dies-ok { $x = do given 5 + 1 { $_++ } }, 'an expression';
    dies-ok { $x = do given (1, 2)[0] { $_ = 3 } }, 'an element of a List';
    sub g { 5 }
    dies-ok { $x = do given g() { $_ = 3 } }, 'the answer of a routine';
    dies-ok { $x = do given 5 { .=succ } }, '.= on a literal';
    is $x, 0, 'nothing was assigned';
    is (S/1/2/ given "12"), '22', 'S/// reads a literal';
}
{
    is (do given my $z = 5 { $_ = 7; $z }), 7, 'a declared variable';
    is (do given my $ = 5 { $_ = 7; $_ }), 7, 'an anonymous one';
    is (do given state $s = 5 { $_ = 7; $s }), 7, 'a state variable';
    my $v;
    is (do given $v = 5 { $_ = 7; $v }), 7, 'an assignment';
    class A { has $.a is rw = 1; has $.b = 1 }
    my $o = A.new;
    my $x = do given $o.a { $_ = 7; 1 };
    is $o.a, 7, 'an `is rw` accessor';
    $x = do given $o.b { try $_ = 7; 1 };
    is $o.b, 1, 'a read-only one';
    my @a = [1, 2],;
    $x = do given @a[0][1] { $_ = 7; 1 };
    is-deeply @a, [[1, 7],], 'an element of an element';
    my %h;
    $x = do given %h<a><b> { .defined };
    is-deeply %h, {}, 'reading a missing one makes nothing';
    $x = do given %h<a><b> { $_ = 7; 1 };
    is-deeply %h, { a => { b => 7 } }, 'writing it does';
    $x = do given @a.head { $_ = 7; 1 };
    is-deeply @a, [7], 'the element a method answers';
}

# `for $y.item` runs once, over the container of `$y`.
{
    my $y = 1;
    for $y.item { $_ = 3 }
    is $y, 3, 'for $y.item';
    for $y.item -> $x is rw { $x++ }
    is $y, 4, 'with an `is rw` parameter';
    for $y.item <-> $x { $x++ }
    is $y, 5, 'with <->';
    for item($y) { $_++ }
    is $y, 6, 'for item($y)';
    $_++ for $y.item;
    is $y, 7, 'as a modifier';
    for $y.item -> $x is copy { $x++ }
    is $y, 7, 'an `is copy` parameter copies';
    my @y = 1, 2;
    for @y[0].item { $_ = 3 }
    is-deeply @y, [3, 2], 'an element';
    my %y;
    for %y<a><b>.item { $_ = 3 }
    is-deeply %y, { a => { b => 3 } }, 'a missing element';
    my $l = (1, 2);
    my $n = 0;
    for $l.item { $n++ }
    is $n, 1, 'a list is one item';
}

# The topic of `given do { ... }`.
{
    my $y = 1;
    given do { $y } { my $c = { $_++ }; $c() }
    is $y, 2, 'a closure writes the topic';
    given ($y if 1) { my &c = -> { $_ = 5 }; c() }
    is $y, 5, 'also of a statement in parentheses';
    given try $y { my &c = -> { $_ = 6 }; c() }
    is $y, 6, 'and of try';
    given do { $y } <-> $x { $x++ }
    is $y, 7, 'a writable parameter';
    throws-like { given do { 5 } <-> $x { } }, X::Parameter::RW, 'which refuses a value';
    throws-like { given (5 if 1) <-> $x { } }, X::Parameter::RW, 'also in parentheses';
    throws-like { given try 5 <-> $x { } }, X::Parameter::RW, 'and of try';
    throws-like { given do { 5 } -> $x is rw { } }, X::Parameter::RW, 'and for `is rw`';
    given do { 5 } -> $x { is $x, 5, 'a plain parameter takes it' }
    given do { 5 } -> \x { is x, 5, 'so does a sigilless one' }
}

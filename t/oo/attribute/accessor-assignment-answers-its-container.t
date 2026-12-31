use Test;

# `$o.a = v` answers the container of the attribute, whatever the invocant is.

plan 71;

class P { has $.x is rw; has @.l is rw; has int $.n is rw }
class Q { has P $.p = P.new }

sub with-element(&code, $x = 1) {
    my @a = P.new(:$x),;
    code(@a);
    @a[0].x
}

is with-element({ (.[0].x = 4)++ }), 5, 'postfix ++ on an assignment through an element';
is with-element({ ++(.[0].x = 4) }), 5, 'prefix ++';
is with-element({ (.[0].x = 4)-- }), 3, 'postfix --';
is with-element({ (.[0].x = 4) += 3 }), 7, 'an operator assignment';
is with-element({ (.[0].x = 4) ~= 'b' }), '4b', 'an operator assignment of strings';
is with-element({ (.[0].x = 4) = 7 }), 7, 'an assignment';
is with-element({ ((.[0].x = 4) = 5)++ }), 6, 'two assignments and a step';
is with-element({ (.[0].x = 4).=succ }), 5, '.=';
is with-element({ (.[0].x = 'xbz') ~~ s/b/Q/ }), 'xQz', 's///';
is with-element({ my $r := (.[0].x = 4); $r = 9 }), 9, 'a bind';
is with-element({ my \r = (.[0].x = 4); r = 9 }), 9, 'a sigilless variable';
is with-element({ my @r; @r[0] := (.[0].x = 4); @r[0] = 6 }), 6, 'a bind of an element';
is with-element({ my $r := do { .[0].x = 4 }; $r = 8 }), 8, 'the last statement of a do block';
is with-element({ my $r := (True ?? (.[0].x = 4) !! 3); $r = 8 }), 8, 'an arm of a conditional';
is with-element({ my $p = a => (.[0].x = 4); $p.value++ }), 5, 'the value of a pair';
is with-element({ my @l := (.[0].x = 4), 5; @l[0]++ }), 5, 'an item of a list';

sub inc($v is rw) { $v++ }
class T { method inc(\v) { v++ } }
is with-element({ inc(.[0].x = 4) }), 5, 'an argument of a sub';
is with-element({ T.inc(.[0].x = 4) }), 5, 'an argument of a method';
is with-element({ my $c = -> \v { v++ }; $c(.[0].x = 4) }), 5, 'an argument of a block';

is with-element(-> @a { .++ given @a[0].x = 4 }), 5, 'given';
is with-element(-> @a { with @a[0].x = 4 { $_ = 5 } }), 5, 'with';
is with-element(-> @a { with @a[0].x = 4 -> $v is rw { $v = 5 } }), 5, 'with and a parameter';
is with-element(-> @a { if (@a[0].x = 4) -> $v is rw { $v = 6 } }), 6, 'if and a parameter';
is with-element(-> @a { for (@a[0].x = 4) { $_++ } }), 5, 'for';
is with-element(-> @a { sub t is rw { @a[0].x = 4 }; t() = 6 }), 6, 'the value of an rw sub';

is with-element({ my $m = 'x'; (.[0]."$m"() = 4)++ }), 5, 'a method name in a string';
is with-element({ (.[0].?x = 4)++ }), 5, '.?';

# Everything is evaluated once.
{
    my @a = P.new, P.new;
    my $i = 0;
    (@a[$i++].x = 4)++;
    is-deeply (@a>>.x, $i), ([5, Any], 1), 'the subscript is evaluated once';

    my $calls = 0;
    class U { has $!v = 1; method v is rw { $calls++; $!v } }
    my $u = U.new;
    ($u.v = 4)++;
    is $calls, 1, 'the method is called once';
    is $u.v, 5, 'and its container is stepped';
    $calls = 0;
    my $r := ($u.v = 4);
    $r = 8;
    is $calls, 1, 'once for a bind';
    is $u.v, 8, 'which reaches the container too';
}
{
    my @a = P.new(x => 1),;
    my $old = @a[0];
    (@a[0].x = do { @a[0] = P.new(x => 7); 4 })++;
    is-deeply ($old.x, @a[0].x), (5, 7), 'the object is chosen before the value runs';
}

# Invocants of other kinds.
{
    my %h = k => P.new;
    (%h<k>.x = 4)++;
    is %h<k>.x, 5, 'an element of a hash';
    my $q = Q.new;
    ($q.p.x = 4)++;
    is $q.p.x, 5, 'a method call';
    sub o { state $o = P.new }
    (o().x = 4)++;
    is o().x, 5, 'a call';
    my $p = P.new;
    for ^3 { ($p.x = $_)++ }
    is $p.x, 3, 'a variable, in a loop';
}
{
    class S {
        has $.x is rw;
        method step { ($.x = 4)++; $!x }
        method bind { my $r := ($.x = 4); $r = 9; $!x }
        method loop { for ($.x = 4) { $_++ }; $!x }
    }
    is S.new.step, 5, '$.x, stepped';
    is S.new.bind, 9, '$.x, bound';
    is S.new.loop, 5, '$.x, in a loop';
}

# What has no Scalar.
{
    my @a = P.new,;
    for (@a[0].l = (4, 5)) { $_++ }
    is-deeply @a[0].l, [5, 6], 'a loop takes the elements of an @ attribute';
    (@a[0].l = (1, 2)).push: 3;
    is-deeply @a[0].l, [1, 2, 3], 'a method on an @ attribute';
    (@a[0].n = 4)++;
    is @a[0].n, 5, 'a native attribute';
}
{
    class I { has $.x is rw = 1 }
    class D { has I $.i handles <x> = I.new }
    my @a = D.new,;
    (@a[0].x = 4)++;
    is @a[0].x, 5, 'a delegated attribute, stepped';
    (@a[0].x = 4) += 2;
    is @a[0].x, 6, 'a delegated attribute and an operator';
}

# Refusals stay.
{
    class R { has $.x = 1 }
    my @a = R.new,;
    throws-like { (@a[0].x = 4)++ }, X::Assignment::RO, 'a read-only attribute';
    class Typed { has Int $.x is rw }
    my @t = Typed.new,;
    throws-like { (@t[0].x = 'a')++ }, X::TypeCheck::Assignment, 'a value of a wrong type';
}

# What the store itself knows: its checks, its messages and its order.
{
    my $calls = 0;
    class Private { has $!v = 1; method v is rw { $calls++; $!v }; method seen { $!v } }
    my $p = Private.new;
    ($p.v = 4)++;
    is-deeply ($p.seen, $calls), (5, 1), 'a method that answers a private attribute runs once';

    my $o = P.new(x => 1);
    my $old = $o;
    $o.x = do { $o = P.new(x => 7); 4 };
    is-deeply ($old.x, $o.x), (4, 7), 'an object that its variable drops meanwhile';

    my $s = 'abc';
    ($s.substr-rw(0, 1) = 'Z') ~= 'Y';
    is $s, 'ZYbc', 'a part of a string';

    my $c = P.new;
    is (($c.x = 3), ($c.x = 7)).gist, '(7 7)', 'two assignments in one list';

    my $pair = a => (my $ = 1);
    $pair.freeze;
    dies-ok { $pair.value = 3 }, 'the value of a frozen pair';
    is $pair.value, 1, '... which stays';
}

# A method that changes an element itself is not called twice.
{
    sub step($x is rw) { $x++ }
    my @a = 1, 2;
    (@a.ASSIGN-POS(0, 5) = 7)++;
    is-deeply @a, [8, 2], 'the element ASSIGN-POS answers is stepped';
    step (@a.ASSIGN-POS(0, 5) = 9);
    is-deeply @a, [10, 2], 'and passed as an rw argument';
    my &store = { @a.ASSIGN-POS(1, 5) = $_ };
    is store(3), 3, 'and is the value of a block';
    is-deeply @a, [10, 3], 'which stored it once';
    my %h;
    (%h.ASSIGN-KEY('a', 5) = 7) += 2;
    is-deeply %h, {a => 9}, 'the element ASSIGN-KEY answers takes an operator';
    (@a.BIND-POS(0, my $z) = 7)++;
    is $z, 8, 'the variable BIND-POS bound is stepped';
    $z = 1;
    is @a[0], 1, 'and stays the element';
    step (%h.BIND-KEY('b', my $y) = 4);
    is %h<b>, 5, 'the variable BIND-KEY bound is passed as an rw argument';
}

# A method written by hand runs once, also with a value that has to be computed.
{
    my $calls = 0;
    class Counted { has $!v = 5; has @!l; method v is rw { $calls++; $!v }; method l is rw { $calls++; @!l } }
    sub three { 3 }
    my $o = Counted.new;
    my @kept = ($o.v = three), 2;
    is-deeply @kept, [3, 2], 'the element of a list';
    is $calls, 1, 'one call';
    my $pair = k => ($o.v = three);
    $pair.value = 9;
    is $calls, 2, 'the value of a Pair, one call';
    is $o.v, 9, 'which is the attribute';
    $calls = 0;
    my @lists = ($o.l = three), 2;
    is $calls, 1, 'an array the method answers, one call';
}

# The array of an attribute has no Scalar around it.
{
    class Lists { has @.l is rw = 1, 2; has %.h is rw }
    my $o = Lists.new;
    my $bound := ($o.l = 4, 5);
    dies-ok { $bound = 12 }, 'a name bound to an assigned array takes no assignment';
    my $hash := ($o.h = a => 1);
    dies-ok { $hash = 12 }, 'nor one bound to a hash';
    dies-ok { $_ = 16 given ($o.l = 4) }, 'nor a topic';
    is-deeply $o.l, [4], 'the array is as it was assigned';
    my $pair = k => ($o.l = 8);
    $pair.value = 22;
    is-deeply $o.l, [22], 'the value of a Pair is the array itself';
}

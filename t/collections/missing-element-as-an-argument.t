use Test;

# A variable bound to an element that does not exist yet (`my $v := %h<X>`)
# names that element wherever it is passed on (#24468).

sub t($v is rw) is rw { $v }

is (try { my %h; my $val := %h<X>; my $z := t($val); $z = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 1';
is (try { my %h; my $val := %h<X>; t($val) = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 2';
is (try { my %h; t(%h<X>) = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 3';
is (try { my %h; my $z := t(%h<X>); $z = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 4';
is (try { my %h; sub g() is rw { my $val := %h<X>; t($val) }; g() = 3; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 5';
is (try { my %h; sub g() is rw { my $val := %h<X>; t($val) }; without g() { $_ = 3 }; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 6';
is (try { my %h; sub g() is rw { t(%h<X>) }; g() = 3; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 7';
is (try { my %h; sub g() is rw { my $val := %h<X>; $val }; g() = 3; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 8';
is (try { my %h; sub g() is rw { my $val := %h<X>; $val }; my $z := g(); $z = 3; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 9';
is (try { my %h; sub g() is rw { %h<X> }; my $z := g(); $z = 3; %h.raku }), '{:X(3)}', 'a missing element handed on, shape 10';
is (try { my @a; my $val := @a[2]; my $z := t($val); $z = 4; @a.raku }), '[Any, Any, 4]', 'a missing element handed on, shape 11';
is (try { my class T { method t($v is rw) is rw { $v } }; my class O { has %.h; method AT-KEY($k) is rw { my $val := %!h{$k}; T.t($val) } }; my $o = O.new; $o<X> = 5; $o.h.raku }), '{:X(5)}', 'a missing element handed on, shape 12';
is (try { my class T { method t($v is rw) is rw { $v } }; my class O { has %.h; method AT-KEY($k) is rw { T.t(%!h{$k}) } }; my $o = O.new; $o<X> = 5; $o.h.raku }), '{:X(5)}', 'a missing element handed on, shape 13';
is (try { my %h; my $val := %h<X>; my $z := t($val); %h.raku }), '{}', 'a missing element handed on, shape 14';
is (try { my %h; my $val := %h<a><b>; my $z := t($val); $z = 4; %h.raku }), '{:a(${:b(4)})}', 'a missing element handed on, shape 15';
is (try { my %h; my $val := %h<X>; with t($val) { } else { $_ = [1] }; %h.raku }), '{:X($[1])}', 'a missing element handed on, shape 16';
is (try { my %h; my $val := %h<X>; t(t($val)) = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 17';
is (try { my %h; my $val := %h<X>; my $z := t(t($val)); $z = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 18';
is (try { my %h; my $val := %h<X>; sub u($v is raw) is raw { $v }; my $z := u($val); $z = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 19';
is (try { my %h; my $val := %h<X>; sub u(\v) is raw { v }; my $z := u($val); $z = 4; %h.raku }), '{:X(4)}', 'a missing element handed on, shape 20';
is (try { my %h; my $val := %h<X>; t($val)++; %h.raku }), '{:X(1)}', 'a missing element handed on, shape 21';
is (try { my %h; my $val := %h<X>; for t($val) { $_ = 7 }; %h.raku }), '{:X(7)}', 'a missing element handed on, shape 22';
# Parameters that bind the value do not take the element.
{
    my %h;
    my $val := %h<X>;
    sub plain($v) { $v.defined }
    sub copy($v is copy) { $v = 2 }
    sub named(:$v is copy) { $v = 2 }
    sub typed(Any :$v is copy = 3) { $v = 2 }
    my class K { method m(:$v is copy) { $v = 2 } }
    nok plain($val), 'a plain parameter reads it as undefined';
    copy($val);
    named(v => $val);
    typed(v => $val);
    K.m(v => $val);
    is %h.elems, 0, 'an `is copy` parameter writes its own container';
    $val = 1;
    is-deeply %h, { X => 1 }, '... and the variable still names the element';
}

# The candidates of a multi.
{
    my class T {
        has $.type = Int;
        multi method a($l is rw where !.defined) is rw { $l }
        multi method a($l is rw) is rw { $l }
        multi method e($l is rw) is rw { $l }
        multi method e($l) is rw { 1 }
        multi method m($l is rw, $m where .defined) is rw { $l }
    }
    my subset Undef where !.defined;
    my class S { multi method a(Undef $l is rw) is rw { $l } }
    my %h;
    T.new.a(%h<A>) = 5;
    T.new.e(%h<B>) = 5;
    is-deeply %h, { A => 5, B => 5 }, 'an `is rw` candidate takes a missing element';
    for T, S -> \C {
        my %g;
        sub f is rw { my $v := %g<X>; C.new.a($v) }
        f() = 5;
        is-deeply %g, { X => 5 }, "a candidate of {C.^name} with a predicate that calls a method";
    }
    my %g;
    sub f is rw { my $v := %g<X>; T.new.m($v, 1) }
    f() = 5;
    is-deeply %g, { X => 5 }, 'the predicate of another parameter';
}
{
    my class T { method tie($l is rw where !.defined) is rw { $l } }
    my class H is Hash {
        method AT-KEY($k, :$check) is rw {
            my $val := callsame;
            with T.new { .tie($val) } else { $val }
        }
    }
    my $h = H.new;
    with $h<ID> { flunk 'no element yet' } else { $_ = [1, 2] }
    is $h.elems, 1, '`else { $_ = … }` stores through an AT-KEY of that kind';
}

# An `is rw` method hands out an attribute that holds a value with a role.
{
    my role Tagged { }
    my class P {
        has $!id;
        method id is rw { $!id //= "a" but Tagged }
        method now { $!id }
    }
    my $p = P.new;
    $p.id = 'n';
    is $p.now, 'n', '`$!id //= "a" but Role` as the last statement of an `is rw` method';
    $p.id = "b" but Tagged;
    $p.id = 'm';
    is $p.now, 'm', '... and once it holds such a value';
}

done-testing;

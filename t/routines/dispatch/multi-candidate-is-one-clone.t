use Test;

plan 17;

# A candidate of a `multi` is one clone for the whole program: its `state`
# variables and `once` go on when the routine around it is called again, and
# whoever calls it. A plain sub starts afresh.

{
    sub m { multi h() { state $n = 0; ++$n }; -> { my sub w(*@r where { True }) { h() }; w() } }
    my &f = m();
    my &g = m();
    is (f(), f(), g(), f(), g()).join, '12345', 'called from a sub in a closure';
}
{
    sub m { sub h() { state $n = 0; ++$n }; -> { my sub w(*@r where { True }) { h() }; w() } }
    my &f = m();
    my &g = m();
    is (f(), f(), g(), f(), g()).join, '12132', '... and a plain sub, for each call around it';
}
{
    sub m { multi h() { state $n = 0; ++$n }; multi h($a) { state $n = 10; ++$n }; h() ~ "," ~ h(1) }
    is (m(), m()).join(' '), '1,11 2,12', 'each candidate has its own';
}
{
    sub m { my multi h() { state $n = 0; ++$n }; start { h() } }
    is (await(m()), await(m())).join, '12', 'in threads';
}
{
    sub m { multi h() { state $n = 0; ++$n }; (1..3).map({ h() }).join }
    is m() ~ m(), '123456', 'called in a .map';
}
{
    my $seen = '';
    for 1..3 { my multi h() { state $n = 0; ++$n }; $seen ~= h() }
    is $seen, '123', 'declared in a loop body';
}
{
    sub c($x) { my multi h() { state @a; @a.push: $x; @a.join }; h() }
    is (c(1), c(5), c(9)).join(' '), '1 15 159', 'a state array';
}
{
    sub a { multi h() { state $n = 0; ++$n }; h() }
    sub b { multi h() { state $n = 0; ++$n }; h() }
    is (a(), b(), a(), b()).join, '1122', 'another declaration of the same text is another candidate';
}
{
    sub m($d) { multi h() { state $n = 0; ++$n }; $d ?? h() ~ m($d - 1) ~ h() !! "" }
    is m(3), '123456', 'around a recursive routine';
}
{
    sub o { my multi h() { state $n = 0; ++$n }; &h }
    my $a = o();
    my $b = o();
    is ($a(), $a(), $b()).join, '123', 'called through its code object';
}
{
    sub m { my multi h() { state $n = 0; ++$n }; my &c = &h.clone; c() ~ h() }
    is (m(), m()).join(' '), '12 34', 'a clone of it';
}

class A { method h { my multi i() { state $n = 0; ++$n }; i() } }
is (A.h, A.h, A.new.h).join, '123', 'in a method';

role R[$x] { method h { my multi i() { state $n = 0; ++$n }; i() } }
class B1 does R[1] { }
class B2 does R[2] { }
is (B1.h, B2.h, B1.h, B2.h).join, '1234', 'in a method of a role';

{
    my $r = 0;
    sub m { multi h() { once { $r++ }; $r }; -> { my sub w(*@r where { True }) { h() }; w() } }
    my &f = m();
    my &g = m();
    is (f(), f(), g(), f(), g()).join, '11111', 'a once';
}
{
    my $r = 0;
    sub m { multi h() { once { $r++ }; $r }; multi h($a) { once { $r += 10 }; $r }; h() ~ "," ~ h(1) }
    is (m(), m()).join(' '), '1,11 11,11', 'the once of each candidate';
}
{
    my $r = 0;
    sub a { multi h() { once $r++; $r }; h() }
    sub b { multi h() { once $r++; $r }; h() }
    is (a(), b(), a(), b()).join, '1222', 'the once of two declarations of the same text';
}
{
    sub e { EVAL 'my $r = 0; sub q { multi h() { once $r++; $r }; h() ~ h() }; q() ~ q()' }
    is (e(), e()).join(' '), '1111 1111', 'the once of each EVAL';
}

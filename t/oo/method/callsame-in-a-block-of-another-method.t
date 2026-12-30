use Test;

# Every method call has a dispatcher of its own. A block that a method of the
# core runs (`.map`, `.grep`, a `for` whose values are wanted ...) finds that
# one, which has nothing to go on to: `callsame` there is Nil (#25550).

plan 32;

class A { method m($x) { "A$x" } }

{
    my class B is A { method m($x) { (1, 2).map({ callwith($_) }).List } }
    is-deeply B.new.m(5), (Nil, Nil), '.map';
}
{
    my class B is A { method m($x) { my @r; for 1, 2 { @r.push: callwith($_) }; @r } }
    is-deeply B.new.m(5), ["A1", Any], 'a `for` statement is no method call';
}
{
    my class B is A { method m($x) { my @r = do for 1, 2 { callwith($_) }; @r } }
    is-deeply B.new.m(5), [Any, Any], '`do for`';
}
{
    my class B is A { method m($x) { my @r = (callwith($_) for 1, 2); @r } }
    is-deeply B.new.m(5), [Any, Any], 'a `for` modifier in parentheses';
}
{
    my class B is A { method m($x) { my @r = do for 1, 2 { callwith($_) }; callsame } }
    is B.new.m(5), 'A5', 'the method can still go on after it';
}
{
    my class B is A { method m($x) { (1, 2).map({ callsame }).eager; callsame } }
    is B.new.m(5), 'A5', '... and after a .map';
}
{
    my class B is A { method m($x) { my &n = nextcallee; (1, 2).map({ n(self, $_) }).List } }
    is-deeply B.new.m(5), ('A1', 'A2'), 'the way out: take the next method first';
}
{
    my class B is A { method m($x) { (1, 2).map({ nextcallee() }).List } }
    is-deeply B.new.m(5), (Nil, Nil), 'nextcallee';
}
{
    my class B is A { method m($x) { (1, 2).map({ lastcall; 1 }).eager; callsame } }
    is B.new.m(5), 'A5', 'lastcall in the block leaves the method alone';
}

{
    my @seen;
    my class B is A {
        method m($x) {
            (1, 2).grep({ @seen.push: callsame.raku; True }).eager;
            (1, 2).first({ @seen.push: callsame.raku; True });
            first({ @seen.push: callsame.raku; True }, 1, 2);
            (1,).sort({ @seen.push: callsame.raku; $_ }).eager;
            (2, 1).sort({ @seen.push: callsame.raku; $_ }).eager;
            1.&{ @seen.push: callsame.raku };
            { @seen.push: callsame.raku }();
        }
    }
    B.new.m(5);
    is @seen.pop, '"A5"', 'a block called directly is part of the method';
    is @seen.unique, 'Nil', '.grep, .first, first, .sort, .&{ }';
}
{
    my class B is A { method m($x) { min(:by({ callsame() // $_ }), 2, 1) } }
    is B.new.m(5), 1, 'min as a routine';
}
{
    my class B is A { method m($x) { await start { callsame } } }
    ok B.new.m(5) === Nil, 'start';
}
{
    my class B is A { method m($x) { my $v = 1; react { $v = callsame }; $v } }
    is-deeply B.new.m(5), Any, 'react';
}
{
    my class B is A {
        method m($x) { my @r; react { whenever Supply.from-list(1) { @r.push: callsame.raku } }; @r }
    }
    is-deeply B.new.m(5), ['Nil'], 'whenever';
}
{
    my class B is A {
        method m($x) { my @r; Supply.from-list(1, 2).tap({ @r.push: callsame.raku }); @r }
    }
    is-deeply B.new.m(5), ['Nil', 'Nil'], '.tap';
}
{
    my @seen;
    my class B is A {
        method m($x) {
            "x" ~~ /x { @seen.push: callsame.raku }/;
            "x" ~~ /x <?{ @seen.push: callsame.raku; True }>/;
            my $s = "xx";
            $s ~~ s:g/x/{ callsame().raku }/;
            @seen.push: $s;
            callsame
        }
    }
    is B.new.m(5), 'A5', 'the method can go on after a regex';
    is @seen.shift, 'Nil', 'a block in a regex';
    is @seen.shift, 'Nil', 'an assertion in a regex';
    is @seen.shift, 'NilNil', 'the replacement of s///';
}

# The other kinds of dispatcher.
{
    multi f(Int $x) { (1, 2).map({ callsame }).List }
    multi f($x) { "any" }
    is-deeply f(3), (Nil, Nil), 'a multi';
    multi g(Int $x) { my @r; @r.push(callsame) for 1; @r }
    multi g($x) { "any" }
    is-deeply g(3), ["any"], 'a multi, directly';
}
{
    sub f($x) { "o$x" }
    &f.wrap({ (1, 2).map({ callwith($_) }).List });
    is-deeply f(3), (Nil, Nil), 'a wrapper';
    sub g($x) { "o$x" }
    &g.wrap({ my @r; for 1, 2 { @r.push: callwith($_) }; @r });
    is g(3)[0], 'o1', 'a wrapper, directly';
}
{
    proto p(|) { my @r = do for 1, 2 { {*} }; @r }
    multi p($x) { "c$x" }
    is-deeply p(3), [Any, Any], '{*} in a `do for`';
    proto q(|) { my @r; for 1, 2 { @r.push: {*} }; @r }
    multi q($x) { "c$x" }
    is-deeply q(3), ["c3", "c3"], '{*} in a `for` statement';
    proto r(|) { 1.&{ {*} } }
    multi r($x) { "c$x" }
    ok r(3) === Nil, '{*} in .&{ }';
}

# What a method or a routine called from the block does is its own affair.
{
    my class B is A { method m($x) { "B" ~ callsame } }
    is (1, 2).map({ B.new.m($_) }).join('|'), 'BA1|BA2', 'a method called in the block';
    is (B.new, B.new)>>.m(1).join('|'), 'BA1|BA1', 'a hyper method call';
    is (B.new,).map(*.m(2)).join, 'BA2', 'a Whatever closure';
    multi f(Int $x) { "i" ~ callsame }
    multi f($x) { "a$x" }
    is (1, 2).map(&f).join('|'), 'ia1|ia2', 'a multi as the block';
    sub g($x) { "g$x" }
    &g.wrap({ "w" ~ callsame });
    is (1, 2).map(&g).join('|'), 'wg1|wg2', 'a wrapped routine as the block';
}

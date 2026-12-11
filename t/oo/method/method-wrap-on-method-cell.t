use Test;
plan 12;

# A direct call of a Method object runs its wraps.
{
    class P1 { method m { "p" } }
    P1.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
    my $meth = P1.^lookup('m');
    is $meth(P1), 'W(p)', 'direct call of a wrapped Method object runs its wrap';
    is P1.m, 'W(p)', 'by-name call runs the wrap';
}

# A wrap of a clone changes the clone only.
{
    class P2 { method m { "p" } }
    P2.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
    my $c = P2.^lookup('m').clone;
    $c.wrap(-> |c { "C(" ~ callsame() ~ ")" });
    is P2.m, 'W(p)', 'wrapping a clone leaves the original alone';
    is $c(P2), 'C(W(p))', 'the clone keeps the wraps it had, plus its own';
}

# A role's method composed into two classes is two methods.
{
    role R3 { method m { "r" } }
    class A3 does R3 { }
    class B3 does R3 { }
    A3.^lookup('m').wrap(-> |c { "A(" ~ callsame() ~ ")" });
    is A3.m, 'A(r)', 'the wrapped class sees its wrap';
    is B3.m, 'r', 'the other class composing the role does not';
}

# A parametric role, too.
{
    role R4[$x] { method m { "r$x" } }
    class A4 does R4[1] { }
    class B4 does R4[1] { }
    A4.^lookup('m').wrap(-> |c { "A(" ~ callsame() ~ ")" });
    is A4.m ~ B4.m, 'A(r1)r1', 'parametric role: only the looked-up class';
}

# Inheritance finds the parent's wrapped method.
{
    class P5 { method m { "p" } }
    class Q5 is P5 { }
    P5.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
    is Q5.m, 'W(p)', 'a subclass call runs the parent method wrap';
}

# restore on the handle removes the wrap from the method.
{
    class P6 { method m { "p" } }
    my $h = P6.^lookup('m').wrap(-> |c { "W(" ~ callsame() ~ ")" });
    is P6.m, 'W(p)', 'wrapped';
    $h.restore;
    is P6.m, 'p', 'restored';
    is P6.^lookup('m')(P6), 'p', 'restored, direct call';
}

# A multi method candidate wrap.
{
    class M7 { multi method f(Int) { "i" }; multi method f(Str) { "s" } }
    M7.^lookup('f').candidates[0].wrap(-> |c { "C(" ~ callsame() ~ ")" });
    is M7.f(1) ~ M7.f("x"), 'C(i)s', 'a candidate wrap runs for that candidate only';
}

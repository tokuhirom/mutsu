use Test;

# Every source of a `Method` object (`.^methods`, `.^method_table`,
# `.candidates`, an accessor, `.^add_method`, `augment`) addresses the one
# wrap chain of its method (ADR-21055 M1): a wrap through any of them is seen
# by the others and by a by-name call, a direct call runs it, and a clone is a
# method of its own. A multi dispatcher's chain is its class's.

plan 21;

my &W = -> |c { "W(" ~ callsame() ~ ")" };
my &C = -> |c { "C(" ~ callsame() ~ ")" };
{
    class A1 { method m { "a" } }
    A1.^methods.first(*.name eq 'm').wrap(&W);
    is A1.m, 'W(a)', '.^methods entry wrap';
    is A1.^lookup('m').is-wrapped, True, 'seen by lookup';
}
{
    class A2 { method m { "a" } }
    A2.^method_table<m>.wrap(&W);
    is A2.m, 'W(a)', '.^method_table entry wrap';
}
{
    class A3 { has $.x = 1 }
    A3.^lookup('x').wrap(-> |c { "X" ~ callsame() });
    is A3.new.x, 'X1', 'accessor wrap';
}
{
    class A4 { multi method f(Int) { "i" }; multi method f(Str) { "s" } }
    my $c = A4.^lookup('f').candidates[0];
    $c.wrap(&W);
    is A4.f(1) ~ A4.f("s"), 'W(i)s', 'candidate wrap';
    is $c(A4, 1), 'W(i)', 'direct call of a wrapped candidate';
}
{
    class A5 { }
    A5.^add_method('m', method { "added" });
    A5.^lookup('m').wrap(&W);
    is A5.m, 'W(added)', 'add_method then wrap';
}
{
    use MONKEY-TYPING;
    class A6 { method m { "a" }; method n { "n" } }
    A6.^lookup('m').wrap(&W);
    augment class A6 { method o { "o" } }
    is A6.m, 'W(a)', 'augment keeps an unchanged method wrap';
    A6.^lookup('o').wrap(&W);
    is A6.o, 'W(o)', 'a method augment added wraps';
    is A6.n, 'n', 'others untouched';
}
{
    class B1 { method m { "b" } }
    B1.^lookup('m').wrap(&W);
    my $m = B1.^methods.first(*.name eq 'm');
    is $m(B1), 'W(b)', '.^methods entry direct call runs wrap';
    is B1.^method_table<m>(B1), 'W(b)', '.^method_table entry direct call';
    my $c = B1.^method_table<m>.clone;
    $c.wrap(&C);
    is B1.m ~ $c(B1), 'W(b)C(W(b))', 'method_table clone';
}
{
    class B2 { multi method f(Int) { "i" }; multi method f(Str) { "s" } }
    my $c = B2.^lookup('f').candidates[0].clone;
    $c.wrap(&C);
    is B2.f(1), 'i', 'candidate clone wrap leaves original';
    is $c(B2, 1), 'C(i)', 'candidate clone direct call';
}
{
    class B3 { has $.x = 1 }
    B3.^lookup('x').wrap(-> |c { "X" ~ callsame() });
    is B3.^lookup('x')(B3.new), 'X1', 'accessor direct call runs wrap';
}
{
    role R4 { method m { "r" } }
    class C4 does R4 { }
    class D4 does R4 { }
    C4.^methods.first(*.name eq 'm').wrap(&W);
    is C4.m ~ D4.m, 'W(r)r', 'role method via .^methods';
}
{
    class B5 { }
    B5.^add_method('m', my method m { "added" });
    my $c = B5.^lookup('m').clone;
    $c.wrap(&C);
    is B5.m ~ $c(B5), 'addedC(added)', 'add_method clone';
}
{
    class D1 { multi method f(Int) { "i" }; multi method f(Str) { "s" } }
    my $h = D1.^lookup('f').wrap(&W);
    is D1.f(1) ~ D1.f("s"), 'W(i)W(s)', 'a dispatcher wrap runs for every candidate';
    $h.restore;
    is D1.f(1), 'i', 'restoring a dispatcher wrap removes it';
    class E1 is D1 { }
    D1.^lookup('f').wrap(&W);
    is E1.f("x"), 'W(s)', 'a subclass call goes through the parent dispatcher wrap';
}

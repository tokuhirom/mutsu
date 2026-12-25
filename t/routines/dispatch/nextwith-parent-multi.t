use Test;

# A parent's multis are part of the running dispatch as far as they match the
# call; when none does, or the running method is no multi, reaching them is a
# new dispatch with the arguments handed on (#23522).
plan 18;

{
    class A1 { multi method f(Str $x) { "A-Str($x)" } }
    class B1 is A1 { multi method f(Int $x) { nextwith("i$x") } }
    is B1.f(1), 'A-Str(i1)', 'nextwith reaches a parent multi for the new argument';
}
{
    class A2 { multi method f(Str $x) { "A-Str($x)" } }
    class M2 is A2 { multi method f(Int $x) { "M" } }
    class B2 is M2 { multi method f(Num $x) { nextwith("s") } }
    is B2.f(1e0), 'A-Str(s)', 'past a class between that does not take it';
}
{
    class A3 { multi method f(Str $x) { "A-Str($x)" }; multi method f($x) { "A-Any($x)" } }
    class B3 is A3 { multi method f(Int $x) { nextwith("i$x") } }
    is B3.f(1), 'A-Any(i1)', 'a parent multi that matches the call itself goes first';
}
{
    class A4 { multi method f(Str $x) { "A-Str" }; multi method f(Int $x) { "A-Int" } }
    class B4 is A4 { multi method f(Int $x) { nextwith("a") } }
    dies-ok { B4.f(1) }, 'and is called even when it refuses the new argument';
    class C4 is A4 { method f($x) { nextwith("a") } }
    is C4.f(1), 'A-Str', 'an only method hands its new arguments to a new dispatch';
    class D4 is A4 { method f($x) { nextwith(2e0) } }
    throws-like { D4.f(1) }, X::Multi::NoMatch, 'which dies when nobody takes them';
}
{
    class A5 { multi method f(Str $x) { "A-Str" } }
    class B5 is A5 { multi method f(Int $x) { nextsame } }
    throws-like { B5.f(1) }, X::Multi::NoMatch, message => /'(A5 '/,
        'nextsame with no parent multi for the argument dies';
    class C5 is A5 { multi method f(Int $x) { callsame; 5 } }
    throws-like { C5.f(1) }, X::Multi::NoMatch, 'so does callsame';
    class D5 is A5 { multi method f(Int $x) { nextcallee()(self, "a") } }
    is D5.f(1), 'A-Str', 'nextcallee gives the parent multi to call';
}
{
    class A6 { method f($x) { "A-only" } }
    class B6 is A6 { multi method f(Str $x) { "B-Str" } }
    class C6 is B6 { multi method f(Int $x) { nextsame } }
    throws-like { C6.f(1) }, X::Multi::NoMatch, 'an only method above does not answer for them';
}
{
    class A7 { multi method gist(Str $x) { "A" } }
    class B7 is A7 { multi method gist(B7:D:) { "B" ~ callsame } }
    like B7.new.gist, /^ 'BB7'/, 'a method of the core does';
}
{
    class A8 { multi method f(Int $x) { nextsame } }
    class B8 is A8 { multi method f(Str $x) { "B" } }
    nok B8.f(1).defined, 'a class below the one that answered had its turn';
    class C8 { multi method f(Int $x) { nextsame }; multi method f(Str $x) { "C" } }
    nok C8.f(1).defined, 'nextsame in the last matching candidate is Nil';
}
{
    class A9 { multi method f(Int $x) { "A" }; multi method f(Str $x) { "S" } }
    class M9 is A9 { multi method f(Int $x, $y) { "M" } }
    class B9 is M9 { multi method f(Int $x) { nextsame } }
    is B9.f(1), 'A', 'a class between with no match is passed by';
}
{
    class G10 { multi method f(Str $x) {} }
    class H10 is G10 { multi method f(Num $x) {} }
    try H10.f(1);
    like $!.message, /'(G10 $' .* '(H10 $'/, 'the refusal lists the candidates under their own classes';
    class I10 { method f(Str $x) {} }
    class J10 is I10 { multi method f(Num $x) {} }
    try J10.f(1);
    unlike $!.message, /'Str $x'/, 'and leaves out an only method above';
}
{
    my @order;
    class A11 { method f(|) { @order.push: 'A' } }
    class B11 is A11 {
        proto method f(|) {*}
        multi method f(Str $x) { @order.push: 'B-Str'; nextsame }
        multi method f(Int $x) { @order.push: 'B-Int'; nextsame }
        multi method f(Num $x) { @order.push: 'B-Num'; nextsame }
    }
    class C11 is B11 { method f(|) { @order.push: 'C'; nextsame } }
    class D11 is C11 {
        proto method f(|) {*}
        multi method f(Int:D $x) { @order.push: 'D-Int'; nextwith ~$x }
        multi method f(Any $x) { @order.push: 'D-Any'; callsame }
    }
    C11.f('a');
    is-deeply @order.List, <C B-Str A>, 'the chosen candidate goes on past its siblings';
    @order = ();
    D11.f(13);
    is-deeply @order.List, <D-Int D-Any C B-Str A>, 'an only method between starts a new dispatch above it';
}

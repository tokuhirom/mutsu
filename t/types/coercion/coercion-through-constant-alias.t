use Test;

# A coercion whose type is spelled through a constant alias.

plan 12;

constant K = Int;
constant L = Str;

sub param(K() $x) { $x }
is-deeply param("3"), 3, 'a parameter';
sub from(K(L) $x) { $x }
is-deeply from("4"), 4, 'both types of a coercion are aliases';
dies-ok { from(4.5) }, 'the source type is checked';
sub ret(--> K()) { "5" }
is-deeply ret(), 5, 'a return type';
my K() $scalar = "6";
is-deeply $scalar, 6, 'a variable';
$scalar = "7";
is-deeply $scalar, 7, 'a later assignment';
class A { has K() $.x; method m(K() $y) { $y } }
is-deeply A.new(x => "8").x, 8, 'an attribute';
is-deeply A.m("9"), 9, 'a method parameter';
is-deeply (-> K() $x { $x })("10"), 10, 'a pointy block';
my @seen;
@seen.push($_) for do for "1", "2" -> K() $x { $x };
is-deeply @seen, [1, 2], 'a loop parameter';
multi either(K() $x) { $x }
is-deeply either("11"), 11, 'a multi';
{
    my constant M = Rat;
    sub inner(M() $x) { $x.^name }
    is inner(1), 'Rat', 'a lexical alias';
}

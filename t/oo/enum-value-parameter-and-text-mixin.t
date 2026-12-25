use Test;

# An enum value as a nameless parameter, and `but "text"` on a value whose
# `.gist` does not ask its `.Str`. Every expected value is Rakudo's.

plan 43;

enum E <a b>;
enum Z <z>;
enum T (one => "x", two => "y");

sub refusal(&code) {
    code();
    CATCH { default { return .message } }
    "accepted"
}

# --- the parameter checks its argument
sub f(a) { "ok" }
is f(a), "ok", 'the value itself binds';
is refusal({ f($_) with b }),
    "Constraint type check failed in binding to parameter '<anon>'; expected E::a but got E::b",
    'another value of the enum is refused';
my $zero = 0;
is refusal({ f($zero) }),
    "Type check failed in binding to parameter '<anon>'; expected E but got Int (0)",
    'the Int behind the value is refused';
my $type = E;
dies-ok { f($type) }, 'the enum type is refused';

my &pointy = -> a, $x { $x };
is pointy(a, 3), 3, 'a pointy block takes the value';
throws-like { pointy(b, 3) }, X::TypeCheck::Binding::Parameter, 'and refuses another one';
my &anon = sub (a) { 1 };
is anon(a), 1, 'an anonymous sub takes the value';
throws-like { anon(b) }, X::TypeCheck::Binding::Parameter, 'and refuses another one';

sub q(E::a) { "ok" }
my $b = b;
is q(a), "ok", 'a qualified name binds';
throws-like { q($b) }, X::TypeCheck::Binding::Parameter, 'and refuses another value';

sub text(one) { "ok" }
my $two = two;
my $x = "x";
is text(one), "ok", 'a value of a Str enum binds';
throws-like { text($two) }, X::TypeCheck::Binding::Parameter, 'another one is refused';
throws-like { text($x) }, X::TypeCheck::Binding::Parameter, 'and so is its string';

sub core(Less) { "ok" }
my $more = More;
is core(Less), "ok", 'a core enum value binds';
throws-like { core($more) }, X::TypeCheck::Binding::Parameter, 'and refuses another one';

class M { method m(a) { "ok" } }
is M.m(a), "ok", 'a method takes the value';
is refusal({ M.m($b) }),
    "Constraint type check failed in binding to parameter '<anon>'; expected E::a but got E::b",
    'and refuses another one with the same text';

multi choose(a) { "first" }
multi choose(b) { "second" }
is choose(a) ~ choose(b), "firstsecond", 'multi candidates are told apart';

# --- and is written as the value
is &f.signature.gist, '(E::a)', '.signature.gist';
is &f.signature.raku, ':(E::a)', '.signature.raku';
is &choose.candidates.map(*.signature.gist).join(" "), '(E::a) (E::b)', 'the candidates';
is M.^lookup("m").signature.gist, '(M $:: E::a, *%_)', 'a method';

# --- numbering after a negated pair
enum N «:!no yes»;
is-deeply no.value, False, ':!key gives False';
is-deeply yes.value, True, 'and the next value follows it';

enum P «:on off»;
is-deeply on.value, True, ':key gives True';
is-deeply off.value, True, 'whose successor is True';

# --- a string mixed in
is (5 but "foo").gist, "foo", 'an Int gists as its Str';
is (5 but "foo").raku, "foo", 'and so does its .raku';
is (1.5 but "foo").gist, "foo", 'a Rat gists as its Str';
is (1i but "foo").raku, "<foo>", 'a Complex puts its Str in brackets';
is (z but "foo").gist, "z", 'an enum value';
is (True but "foo").gist, "True", 'a Bool';
is ((1, 2) but "foo").gist, "(1 2)", 'a List';
is ([1, 2] but "foo").raku, '[1, 2]', 'an Array';
is ({ a => 1 } but "foo").gist, "\{a => 1}", 'a Hash';
is ((a => 1) but "foo").gist, "a => 1", 'a Pair';
is ("abc" but "foo").gist, "abc", 'a Str';
is ((1..3) but "foo").gist, "1..3", 'a Range';
is ((1, 2) but "foo").Str, "foo", '.Str is always the string';

role Named { method Str { "named" } }
role Plain { }
is (5 but Named).raku, "named", "a role's Str is what Int.raku writes";
is (1i but Named).raku, "<named>", 'and Complex.raku';
is (5 but Plain).raku, "5", 'a role without one changes nothing';

enum Twice <s t s>;
is Twice::s.value, 2, 'the last of two equal keys is the qualified one';

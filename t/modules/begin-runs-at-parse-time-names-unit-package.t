use v6;
use Test;

# ADR-19959 §2.1 (#20243): a purely declarative package of the program
# composes when the parser closes it, so a top-level `BEGIN` after it may name
# it, and change it through its metaobject, at parse time. The unit adopts the
# composed package. Every expectation is what rakudo prints.

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes it only if it ran at
# parse time.
for (
    'class Foo { method a { 1 } }; BEGIN { Foo.^add_method("b", method { 2 }); say "begin" }; 1 +;',
        "begin\n", 'a BEGIN adding a method to a unit class',
    'class V is Version { }; BEGIN { say V.^name }; 1 +;',
        "V\n", 'a BEGIN naming a unit class with a core parent',
    'class P { has $.v = 3 }; class C is P { }; BEGIN { say C.^mro.map(*.^name).join(",") }; 1 +;',
        "C,P,Any,Mu\n", 'a BEGIN naming a subclass of a unit class',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what runs at parse time";
}

class Foo { method a { 1 } }
BEGIN { Foo.^add_method('b', method { 2 }) }
is Foo.new.b, 2, 'the unit sees the method the BEGIN added';

# The unit's methods close over the unit's frame.
my $x = 5;
class Reads { has $.v = 3; method get { $!v + $x } }
$x = 7;
is Reads.new.get, 10, 'a method reads the unit variable as the unit set it';

class Priv {
    method request($m) { 'pub:' ~ self!request($m) }
    method !request($m) { "priv:$m" }
}
is Priv.new.request('GET'), 'pub:priv:GET', 'a public and a private method of one name';

class Tie {
    multi method m(Int $x) is default { "a" }
    multi method m(Int $x) { "b" }
}
is Tie.m(1), 'a', 'two candidates of one signature keep their bodies';

class Augmented { method a { 1 } }
use MONKEY-TYPING;
augment class Augmented { method c { 3 } }
class AfterAugment is Augmented { }
is AfterAugment.new.c, 3, 'a package declared after an augment sees it';


use v6;
use Test;

# A number written for a variable of an enum, or of a class or role that is
# numeric, is refused before anything runs (#24660).

plan 40;

sub refused($code, $type, $suggestion, $name, :$var = '$x') {
    my $ran = False;
    my $*RAN := $ran;
    try EVAL "\$*RAN = True; $code";
    is $!.^name.split('+')[0], 'X::Syntax::Number::LiteralType', "$name: the exception";
    ok $!.message.words.join(' ').contains(
        "variable ($var) of type $type. You can declare the variable to be of type $suggestion,"),
        "$name: the message" or diag $!.message;
    nok $ran, "$name: nothing ran";
}

refused 'enum Aa <Red>; my Aa $x = 5', 'Aa', 'Int', 'an enum';
refused 'enum Ab <Red>; if 0 { my Ab $x = 1.5 }', 'Ab', 'Cool', 'a Rat in a branch not taken';
refused 'enum Ac (A => 1.5); my Ac $x; $x = 1.5', 'Ac', 'Rat', 'an enum of Rats, assigned later';
refused 'enum Ad <Red>; my Red $x = 5', 'Ad', 'Int', 'a value of the enum as the type';
refused 'class Ae is Int { }; my Ae $x = 5', 'Ae', 'Int', 'a class that is Int';
refused 'class Af is Int { }; class Ag is Af { }; my Ag $x = 1.5', 'Ag', 'Real', 'its subclass, given a Rat';
refused 'role Ah does Real { }; class Ai does Ah { }; my Ai $x = 5', 'Ai', 'Real', 'a class that does Real';
refused 'role Aj does Real { }; my Aj $x = 5', 'Aj', 'Aj', 'a role that does Real';
refused 'class Ak { class M is Int { } }; my Ak::M $x = 5', 'Ak::M', 'Int', 'a class in a package';
refused 'my Order $x = 1', 'Order', 'Int', 'a core enum';
refused 'my Duration $x = 5', 'Duration', 'Real', 'Duration';
refused 'enum Al <Red>; class Am { has Al @.c = 5 }', 'Al', 'Int', 'an attribute', :var<@.c>;

# What a variable of such a type may be given, or is only judged when it runs.
lives-ok { EVAL 'my Real $x = 5; my Numeric $y = <1+2i>; my Rational $z = 1.5' }, 'the core roles take numbers';
lives-ok { EVAL 'enum An <Red Blue>; my An $x = Blue; $x = An(0)' }, 'a value of the enum';
is EVAL('my subset Order of Int; my Order $x = 5; $x'), 5, 'a subset called as a core enum';
is EVAL('sub f(::Ao $a) { my Ao $x = 5; $x }; enum Ao <Red>; f(1)'), 5, 'a type capture called as an enum';

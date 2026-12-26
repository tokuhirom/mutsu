use v6;
use Test;

# A routine whose signature is its placeholders is judged by them, at compile
# time where the arguments are literals and by the binder otherwise (#24325).

plan 29;

sub refused($code, $message) {
    my $ran = False;
    my $*RAN = -> { $ran = True };
    try EVAL '$*RAN(); ' ~ $code;
    my $error = $!;
    subtest $code, {
        plan 2;
        nok $ran, 'nothing ran';
        is $error.message.lines.join(' '), $message, 'the message';
    }
}

sub never($call, $signature) { "Calling $call will never work with declared signature $signature" }

refused 'sub f { $:a }; f', never('f()', '(Mu :$a!)');
refused 'sub f { @:a }; f', never('f()', '(:@a!)');
refused 'sub f { $^a }; f', never('f()', '(Mu $a)');
refused 'sub f { $^a; $:b }; f 1', never('f(Int)', '(Mu $a, Mu :$b!)');
refused 'sub f { $:a; $^b }; f', never('f()', '(Mu $b, Mu :$a!)');
refused 'sub f { $^a; $^b }; f 1, 2, 3', never('f(Int, Int, Int)', '(Mu $a, Mu $b)');
refused 'sub f { @^a }; f 1', never('f(Int)', '(@a)');
refused 'sub f { $:a; @_ }; f', never('f()', '(Mu :$a!, *@_)');
refused 'sub f { }; f 1', never('f(Int)', '()');
refused 'sub f() { }; f 1', never('f(Int)', '()');
refused 'sub f { %_ }; f 1', never('f(Int)', '(*%_)');
refused 'sub f { 5 }; sub g { f 1 }', never('f(Int)', '()');
refused 'multi f { }; f 1', 'Calling f(Int) will never work with any of these multi signatures:     ()';

sub too-many($n, $got) {
    "Too many positionals passed; expected $n argument{ $n == 1 ?? '' !! 's' } but got $got"
}

my $x = 3;
sub one { $^a }
sub two { $^a; $^b }
sub named { $:a }
sub both { $^a; $:b }
sub rest { $^a; @_ }
sub code { &^a }
sub list { @^a }
sub written(:$a!) { $a }
sub written-both($b, :$a!) { $a }

throws-like { one($x, $x) }, Exception, message => too-many(1, 2), 'one placeholder, two arguments';
throws-like { one(|(1, 2)) }, Exception, message => too-many(1, 2), 'slipped';
throws-like { two(|(1, 2, 3)) }, Exception, message => too-many(2, 3), 'two placeholders';
throws-like { named($x) }, Exception, message => too-many(0, 1), 'a named one takes no positional';
throws-like { named($x, :a(1)) }, Exception, message => too-many(0, 1), 'even when it is passed';
throws-like { both($x, $x, :b(1)) }, Exception, message => too-many(1, 2), 'a positional and a named one';
throws-like { both($x) }, Exception, message => q[Required named parameter 'b' not passed], 'a missing named one';
is-deeply rest(1, 2, 3), [2, 3], '@_ takes the rest';
is both($x, :b(4)), 4, 'a call that fits';

throws-like { written($x) }, Exception, message => too-many(0, 1), 'the count comes before a missing named argument';
throws-like { written-both($x, $x) }, Exception, message => too-many(1, 2), 'with a positional too';

throws-like { code($x) }, X::TypeCheck::Binding::Parameter,
    message => q[Type check failed in binding to parameter '&a'; expected Callable but got Int (3)], '&^a';
throws-like { list($x) }, X::TypeCheck::Binding::Parameter,
    message => q[Type check failed in binding to parameter '@a'; expected Positional but got Int (3)], '@^a';

is EVAL('sub g { @_.elems }; g(1, 2)'), 2, 'a routine that reads @_ takes any number';
is EVAL('sub g { my &h = { @_ }; 7 }; g'), 7, 'a nested block has its own @_';
is EVAL('sub g { $^b; $:a; }; &g.signature.gist'), '(Mu $b, Mu :$a!)', 'positional placeholders come first';

use v6;
use Test;

# Parameters no signature may hold are refused at compile time in the block of
# every statement, as they are for a routine (#24325).

plan 33;

sub refused($code, $class, $message, $name = $code) {
    my $ran = False;
    my $*RAN = -> { $ran = True };
    try EVAL '$*RAN(); ' ~ $code;
    my $error = $!;
    subtest $name, {
        plan 3;
        nok $ran, 'nothing ran';
        is $error.^name.split('+')[0], $class, 'the class';
        is $error.message.lines.join(' '), $message, 'the message';
    }
}

my $order = 'X::Parameter::WrongOrder';
refused 'for 1 -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'for 1 -> $a = 5, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'for 1 -> :$a, $x { }', $order, 'Cannot put required parameter $x after named parameters';
refused 'for 1 -> *@a, $b { }', $order, 'Cannot put required parameter $b after variadic parameters';
refused 'for 1 -> *@a, $b? { }', $order, 'Cannot put optional positional parameter $b after variadic parameters';
refused 'for 1 -> :$a, $b? { }', $order, 'Cannot put optional positional parameter $b after named parameters';
refused 'if 1 -> :$a, $x { }', $order, 'Cannot put required parameter $x after named parameters';
refused 'if 0 { } elsif 1 -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'if 0 { } else -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'unless 0 -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'with 1 -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'given 1 -> $a?, $b { }', $order, 'Cannot put required parameter $b after optional parameters';
refused 'while 1 -> :$a, $b { }', $order, 'Cannot put required parameter $b after named parameters';
refused 'for 1 -> $a! = 5 { }', 'X::Parameter::Default', 'Cannot put default on required parameter $a';

my $again = 'X::Redeclaration';
refused 'for 1 -> $x, $x { }', $again, q[Redeclaration of symbol '$x'.];
refused 'with 1 -> $x, $x { }', $again, q[Redeclaration of symbol '$x'.];
refused 'until 1 -> $x, $x { }', $again, q[Redeclaration of symbol '$x'.];
refused 'my &f = -> $x, $x { }', $again, q[Redeclaration of symbol '$x'.];
refused 'my &f = -> $x, :$x { }', $again, q[Redeclaration of symbol '$x'.];
refused 'sub f($x, $x) { }', $again, q[Redeclaration of symbol '$x'.];

# What a parameter unpacks into is in the same scope.
refused 'sub f($a, ($a, $b)) { }', $again, q[Redeclaration of symbol '$a'.];
refused 'sub f($x ($x)) { }', $again, q[Redeclaration of symbol '$x'.];
refused 'sub f((:$x), (:$x)) { }', $again, q[Redeclaration of symbol '$x'.];
refused 'sub f(($a, $b), ($c, ($a))) { }', $again, q[Redeclaration of symbol '$a'.];
refused 'my &f = -> ($a, $b), $a { }', $again, q[Redeclaration of symbol '$a'.];
refused 'class A { method m($a, ($a)) { } }', $again, q[Redeclaration of symbol '$a'.];

# These stay accepted.
lives-ok { EVAL 'sub f(($, $), ($, $)) { }' }, 'anonymous parameters may repeat';
lives-ok { EVAL 'sub f([$a, *@], [$b, *@]) { }' }, 'and anonymous slurpies';
lives-ok { EVAL 'my &f = -> @x, $x { }' }, '@x and $x are two variables';
is EVAL('my @r; for 1 -> $a, $b? { @r.push($b.defined) }; @r'), (False,), 'an optional last parameter';
is EVAL('my @r; for (a => 2,) -> (:$key, :$value) { @r.push($key, $value) }; @r'), <a 2>, 'a pair unpacked';
is EVAL('my @r; for ([[2],],) -> [[$b]] { @r.push($b) }; @r'), (2,), 'a pattern in a pattern';
lives-ok { EVAL 'sub f((:$a, |), (:$b, |)) { }' }, 'a bare | may repeat';

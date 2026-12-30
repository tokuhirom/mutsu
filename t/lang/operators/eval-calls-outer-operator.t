use Test;

# An EVAL'd expression that calls an operator declared around it (#21074):
# the call is judged by the signature the operator has where the EVAL stands.

plan 25;

sub postfix:<!>(UInt:D $n) { [*] 1..$n }
is EVAL('3!-4+5!'), 122, 'an only postfix';
is (^4).map({ EVAL "$_!+1" }).join(','), '2,2,3,7', '... in a loop';

sub infix:<plus2>(Int $a, Int $b --> Int) { $a + $b + 2 }
is EVAL('3 plus2 4'), 9, 'an only infix with a return type';
my $ran;
try EVAL '$ran = 1; "a" plus2 4';
ok $!.defined, 'an argument that never fits is refused';

multi sub postfix:<¡>(Int $n) { "int $n" }
multi sub postfix:<¡>(Str $n) { "str $n" }
is EVAL('3¡'), 'int 3', 'a multi postfix, first candidate';
is EVAL('"x"¡'), 'str x', '... second candidate';
try EVAL '$ran = 1; 2.5¡';
ok $!.defined, '... and no candidate';

{
    sub postfix:<!>(Str $s) { "inner $s" }
    is EVAL('"q"!'), 'inner q', "a block's operator over the file's";
    try EVAL '3!';
    ok $!.defined, "... whose signature judges the call";
}
is EVAL('4!'), 24, "the file's again after the block";

sub apply(&postfix:<!>) { EVAL '5!' }
is apply(-> $x { "param $x" }), 'param 5', 'an operator taken as a parameter';

sub prefix:<§>($x, :$twice) { $twice ?? $x * 2 !! $x + 1 }
is EVAL('§4'), 5, 'an untyped prefix with a named parameter';

sub postfix:<‼> { "slurped @_[]" }
is EVAL('3‼'), 'slurped 3', 'an operator without a signature';

class Money { has $.n }
sub infix:<cash>(Money $a, Money $b) { $a.n + $b.n }
is EVAL('Money.new(:n(1)) cash Money.new(:n(2))'), 3, "a parameter of the program's type";
try EVAL '1 cash 2';
ok $!.defined, '... refuses another';

multi sub infix:<⊖>(Int $a, Int $b) is tighter(&infix:<*>) { $a - $b }
is EVAL('2 * 5 ⊖ 3'), 4, 'a multi infix keeps its precedence';
multi sub circumfix:<⟦ ⟧>(Int $n) { "[$n]" }
is EVAL('⟦3⟧'), '[3]', 'a multi circumfix';
class Vec { has $.x }
multi sub infix:<*>(Vec $a, Vec $b) { $a.x * $b.x }
multi sub infix:</>(Vec $a, Vec $b) { $a.x / $b.x }
is EVAL('1 + 2 * 3 / 2 - 1'), 3, 'a candidate for a core operator leaves its precedence';
is EVAL('Vec.new(:x(2)) * Vec.new(:x(3))'), 6, '... and is called';
is EVAL('Vec.new(:x(6)) / Vec.new(:x(3)) + 1'), 3, '... also when its name is a slash';
proto sub prefix:<¿>(|) {*}
multi sub prefix:<¿>(Str $s) { "$s?" }
is EVAL('¿"q"'), 'q?', 'a multi prefix with a proto';
is EVAL('EVAL("3¡")'), 'int 3', 'an EVAL in the EVAL';

module Inner {
    multi sub postfix:<‡>(Int $n) { "dagger $n" }
    our sub run { EVAL '3‡' }
    module Deeper { our sub run { EVAL '4‡' } }
}
is Inner::run(), 'dagger 3', "a multi of the package's";
is Inner::Deeper::run(), 'dagger 4', '... from a package in it';
dies-ok { EVAL '3‡' }, '... which is not seen outside';

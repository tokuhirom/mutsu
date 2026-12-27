use v6;
use Test;

# A return constraint is one type or one value at the end of the signature.

plan 19;

for 'sub f(--> 5 6) { }', 'method f(--> 5 6) { }', 'my $f = sub (--> 5 6) { }',
    'my $f = -> $x --> 5 6 { }', 'my $f = -> $x --> Int Str { }', 'sub f(--> Int Str) { }',
    'sub f(--> "a" "b") { }', 'sub f(--> 1 + 2) { }', 'sub f(--> Int $x) { }',
    'sub f(--> Array [Int]) { }', 'sub f($x --> 5, $y) { }' -> $code {
    throws-like { EVAL $code }, X::Syntax::Malformed, "$code is refused",
        message => 'Malformed return value (return constraints only allowed at the end of the signature)';
}

sub space(--> "a b") { }
is space, 'a b', 'white space in a string';
sub gap(  -->   5   ) { }
is gap, 5, 'white space around it';
sub commented(--> 5 # five
) { }
is commented, 5, 'a comment behind it';
sub of-type(--> Array of Int) { Array[Int].new(1) }
is of-type.^name, 'Array[Int]', 'Array of Int';
sub two-args(--> Hash[Int, Str]) { Hash[Int, Str].new }
is two-args.^name, 'Hash[Int,Str]', 'white space inside the type arguments';
my $pointy = -> --> 5 { };
is $pointy(), 5, 'a pointy block';
my $lines = sub (
    $x
    --> Int
) { $x };
is $lines(3), 3, 'on lines of its own';
is &two-args.returns.^name, 'Hash[Int,Str]', '.returns';

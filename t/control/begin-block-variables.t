use v6;
use Test;

# A variable that a `BEGIN { }` block declares ends with the block (#25432).

plan 19;

sub refused(Str $code, Str $what) {
    throws-like { EVAL $code }, X::Undeclared, $what;
}

refused 'BEGIN { my $bv = 3 }; $bv', 'a scalar';
refused 'BEGIN { my @bv = 1, 2 }; @bv', 'an array';
refused 'BEGIN { my ($bv, $bw) = 3, 4 }; $bw', 'one of a list';
refused 'BEGIN { my $bv = 3; 1 }; $bv', 'a declaration that is not the last statement';
refused 'BEGIN { if 1 { my $bv = 3 } }; $bv', 'one of a block inside';
refused 'BEGIN { state $bv = 3 }; $bv', 'a state variable';
refused 'my $y = BEGIN { my $bv = 3 }; $bv', 'one of a `BEGIN` that is a value';
refused '{ BEGIN { my $bv = 3 }; $bv }', 'in a block';
refused 'sub f { BEGIN { my $bv = 3 }; $bv }; f', 'in a sub';
refused 'class BC { BEGIN { my $bv = 3 }; method m { $bv } }; BC.m', 'in a class';
throws-like { EVAL 'BEGIN { my &bf = { 3 } }; bf()' }, X::Undeclared::Symbols, 'a code variable';

BEGIN my $statement = 3;
is $statement, 3, 'the statement form declares in the scope around it';
my $around = 7;
BEGIN { my $around = 3 }
is $around, 7, 'a variable of the same name around the block';
BEGIN { my $kept = 3; our sub reads { $kept++ } }
is (OUR::<&reads>(), OUR::<&reads>()).join(','), '3,4', 'a sub of the block keeps the variable';
my &closure;
my &counts;
BEGIN { my $kept = 5; &counts = { $kept++ } }
is (counts(), counts()).join(','), '5,6', 'and so does a closure';
is (BEGIN { my $x = 3; $x + 1 }), 4, 'the value of a block';
BEGIN { my $x = 4; EVAL '$x++'; &closure = { $x } }
is closure(), 5, 'an EVAL in the block';

sub sees-dynamic { $*BV.defined }
BEGIN { my $*BV = 3 }
nok sees-dynamic(), 'a dynamic variable is gone after the block';
my $in-block;
BEGIN { my $*BV = 3; $in-block = sees-dynamic() }
ok $in-block, '... and is there for what the block calls';

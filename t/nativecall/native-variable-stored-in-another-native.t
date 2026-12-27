use Test;

# A native variable or the call of a routine that returns a native converts to
# the native type it is stored into (#24992).

plan 27;

my int $i = 3;
my num $n = 3.7e0;
my str $s = "4.5";
my uint8 $u8 = 4;

{ my num $y; $y = $i; is $y, 3e0, 'int into num, assignment'; is $y.^name, 'Num', 'and it is a Num' }
{ my num $y = $i; is $y, 3e0, 'int into num, initializer' }
{ my num $y = $u8; is $y, 4e0, 'uint8 into num' }
{ my int $y = $n; is $y, 3, 'num into int truncates' }
{ my str $y = $i; is $y, '3', 'int into str' }
{ my str $y = $n; is $y, '3.7', 'num into str' }
{ my num $y = $s; is $y, 4.5e0, 'str into num' }
{ my num $y = $i * 2; is $y, 6e0, 'an int product into num' }
{ my num $y = -$i; is $y, -3e0, 'a negated int into num' }
{ my num $y = $i * $n; is-approx $y, 11.1e0, 'int times num' }

sub four(--> int) { 4 }
{ my num $y = four(); is $y, 4e0, 'the call of a routine returning int' }
{ my num $y; my int $k = 5; my $r = ($y = $k); is $r, 5e0, 'the value of the assignment' }

dies-ok { my Int $b = 3; my num $y; $y = $b }, 'so is an Int variable';
dies-ok { my str $t = "4.5x"; my num $y = $t }, 'a str that is no number';

# What a routine with a native return type may answer.
sub str-for-int(--> int) { "7" }
sub str-for-int-returned(--> int) { return "7" }
sub str-for-int-of($a --> int) { $a }
sub int-for-num($a --> num) { $a }
sub int-for-str($a --> str) { $a }
sub int-for-int($a --> int) { $a }
throws-like { str-for-int() }, X::TypeCheck::Return, 'a Str for int';
throws-like { str-for-int-returned() }, X::TypeCheck::Return, 'a returned Str for int';
throws-like { str-for-int-of("7") }, X::TypeCheck::Return, 'a Str argument for int';
throws-like { int-for-num(1) }, X::TypeCheck::Return, 'an Int for num';
throws-like { int-for-str(1) }, X::TypeCheck::Return, 'an Int for str';
dies-ok { int-for-int(Int) }, 'a type object for int';
is int-for-int(7), 7, 'an Int for int';
is int-for-num(7e0), 7e0, 'a Num for num';

# A native variable is the value of a pair with a key that is no identifier.
{ my int $c = 32; my $p = 7 => $c; $c = 9; is $p.value, 32, 'a computed key keeps the value' }
{ my int $c = 32; my $p = (a => $c); $c = 9; is $p.value, 9, 'an identifier key follows the variable' }
{ my int $c = 32; my $p = (:$c); $c = 9; is $p.value, 9, 'so does a colonpair' }
{ my Int $c = 32; my $p = 7 => $c; $c = 9; is $p.value, 9, 'and any key of a variable that is not native' }

# A `multi` declared inside a routine or a block and called after it returned
# still reaches what is declared beside it.
use Test;
plan 8;

class A {
    has %!v = a => 5;
    method attribute { multi sub S($x) { %!v<a> + $x }; &S }
    method lexical   { my $y = 7; multi sub T($x) { $y + $x }; &T }
    method helper    { my sub h($x) { $x * 2 }; multi sub U($x) { h($x) }; &U }
}
is A.new.attribute.(4), 9, 'an attribute of the object of a method';
is A.new.lexical.(4), 11, 'a variable of a method';
is A.new.helper.(4), 8, 'a sub of a method';

sub variable { my $y = 9; multi sub V($x) { $y + $x }; &V }
sub helper { my sub h($x) { $x * 3 }; multi sub W($x) { h($x) }; &W }
sub named { my sub h($x) { $x * 4 }; multi sub N($x, :$by = 1) { h($x) * $by }; &N }
is variable().(4), 13, 'a variable of a sub';
is helper().(4), 12, 'a sub of a sub';
is named().(4, by => 2), 32, 'with a named argument';
is named().(4), 16, 'and without it';

my &b = do { my sub h($x) { $x * 5 }; multi sub B($x) { h($x) }; &B };
is b(4), 20, 'a sub of a block';

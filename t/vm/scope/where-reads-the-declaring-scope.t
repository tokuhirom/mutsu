use Test;

# The `where` of a multi candidate reads the variables of the scope the
# candidate is written in, while the dispatcher still chooses. It read the
# `my $v` of the block that makes the call.

plan 13;

my $v = 1;
my \t = 1;
my &c = { 1 };
my @l = 1, 2;

multi scalar-of(Int $x where $x > $v) { 'big' }
multi scalar-of(Int $x) { 'small' }
multi curried(Int $x where * > $v) { 'big' }
multi curried(Int $x) { 'small' }
multi term-of(Int $x where $x > t) { 'big' }
multi term-of(Int $x) { 'small' }
multi curried-term(Int $x where * > t) { 'big' }
multi curried-term(Int $x) { 'small' }
multi code-of(Int $x where $x > c()) { 'big' }
multi code-of(Int $x) { 'small' }
multi array-of($x where $x ~~ any(@l)) { 'in' }
multi array-of($x) { 'out' }
multi literal(4 where $v == 1) { 'big' }
multi literal(Int $x) { 'small' }
multi deferring(Int $x where $x > $v) { callwith(0) }
multi deferring(Int $x) { "small$x" }
multi infix:<over>(Int $x where $x > $v, $) { 'big' }
multi infix:<over>(Int $x, $) { 'small' }
sub escaping { my $v = 1; my multi f(Int $x where $x > $v) { 'big' }; my multi f(Int $x) { 'small' }; &f }

{
    my $v = 9;
    my \t = 9;
    my &c = { 9 };
    my @l = 9;
    is scalar-of(4), 'big', 'a scalar';
    is curried(4), 'big', 'in a curried clause';
    is term-of(4), 'big', 'a sigilless variable';
    is curried-term(4), 'big', 'a sigilless variable in a curried clause';
    is code-of(4), 'big', 'a code variable';
    is array-of(2) ~ array-of(9), 'inout', 'an array';
    is literal(4), 'big', 'beside a literal';
    is deferring(4), 'small0', 'of a candidate that defers';
    is 4 over 1, 'big', 'of an operator';
    is escaping()(4), 'big', 'of a dispatcher that left its scope';
}

$v = 9;
is scalar-of(4), 'small', 'the variable as it is at the call';
is curried(4), 'small', '... in a curried clause';

my $n = 0;
multi counting(Int $x where { $n++; True }) { $n }
counting(1);
ok $n > 0, 'a clause writes the variable';

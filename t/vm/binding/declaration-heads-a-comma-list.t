use Test;

# https://github.com/tokuhirom/mutsu/issues/23397
# A declaration without an initializer is a term, so a comma after it makes a
# list.

plan 15;

sub one      { my $x, }
sub two      { my $x, my $y }
sub item     { my $x, 5 }
sub an-array { my @x, }
sub mixed    { my $x, my @y, 3 }
sub hash     { my %x, 3 }
sub typed    { my Int $x, }
sub ours     { our $our, 5 }
sub states   { state $x, 5 }
sub modified { my $x, 5 if 1 }
sub last-one { my $x; my $y, }

is-deeply one(), (Any,), 'a trailing comma';
is-deeply two(), (Any, Any), 'two declarations';
is-deeply item(), (Any, 5), 'a declaration and a value';
is-deeply an-array().raku, '([],)', 'an array';
is-deeply mixed().raku, '(Any, [], 3)', 'a mixed list';
is-deeply hash().raku, '({}, 3)', 'a hash';
is-deeply typed(), (Int,), 'a typed scalar';
is-deeply ours(), (Any, 5), 'an our variable';
is-deeply states(), (Any, 5), 'a state variable';
is-deeply modified(), (Any, 5), 'with a statement modifier';
is-deeply last-one(), (Any,), 'as the last statement';

my $a, my $b;
$a = 1;
$b = 2;
is $a + $b, 3, 'the variables stay in scope';

my $c, $c = 5;
is $c, 5, 'a later item can assign the variable';

my $d ,
  my $e;
$e = 4;
is $e, 4, 'over two lines';

dies-ok { EVAL 'my ::foo $x, say $x' }, 'an unbound type capture';

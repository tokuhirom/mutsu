use Test;

# `::('Nil')` is the `Nil` the bareword is, so assigning it resets a scalar
# to its default as a literal `Nil` does (#21198).

plan 6;

my $x = ::('Nil');
is $x.WHAT.raku, 'Any', 'a scalar assigned ::("Nil") is Any';

my @a = ::('Nil');
is @a.raku, '[Any]', 'an array element assigned ::("Nil") is Any';

my Int $i = 5;
$i = ::('Nil');
is $i.raku, 'Int', 'a typed scalar resets to its type object';

sub f { ::('Nil') }
my $y = f;
is $y.WHAT.raku, 'Any', 'through a routine return';

ok ::('Nil') =:= Nil, '::("Nil") is Nil';
is ::('Nil').raku, 'Nil', 'its .raku is Nil';

use Test;
plan 19;

# Shaped ASSIGN-POS returns the value, unlike AT-POS (#23890).
my @a[2];
my $i = 0;
my $bound := (@a[$i++] = 5);
is $i, 1, 'the subscript runs once';
is $bound, 5, 'a bind gets the stored value';
dies-ok { $bound = 6 }, 'the result is immutable';
is @a[0], 5, 'the bind did not reach the element';
dies-ok { (@a[0] = 7) = 8 }, 'a second assignment fails';
is @a[0], 7, 'the first assignment succeeded';
is (@a[0] = 9).VAR.^name, 'Int', 'the result has no Scalar container';
my $direct := @a[0];
$direct = 10;
is @a[0], 10, 'an ordinary bind still aliases the element';
my $compound := (@a[0] += 1);
$compound = 12;
is @a[0], 12, 'operator assignment uses the element';

my @matrix[2;2];
dies-ok { (@matrix[1;0] = 4) = 5 }, 'multidimensional assignment';
sub store(@array) { (@array[0] = 3) = 4 }
dies-ok { store(@a) }, 'a shaped argument';
my @plain;
store(@plain);
is @plain[0], 4, 'the same sub can still write through an ordinary array';

dies-ok { (@a[0] = 5)++ }, 'increment needs a container';
my $write = sub ($x is rw) { $x = 8 };
dies-ok { $write(@a[0] = 5) }, 'an rw parameter needs a container';
ok (@a[0] = 5) =:= 5, 'identity with the stored value';
nok (@a[0] = 5) =:= @a[0], 'distinct from the element';
ok (@a[0] = 5) =:= (@a[1] = 5), 'both stores return the same value';
ok (@plain[0] = 5) =:= (@plain[0] = 6), 'ordinary stores name the same element';
my int @native[2];
is (@native[0] = 4).VAR.^name, 'Int', 'native shaped array';

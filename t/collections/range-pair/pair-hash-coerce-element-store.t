use Test;

plan 5;

# Storing an element through a coercion of a value that is not an aggregate
# (`%$pair<k> = v`) stores into a temporary, as in rakudo: no error, and the
# Pair is unchanged.
my $t = value => 8;
is (%$t<value> = 9), 9, 'the store answers the assigned value';
is $t.value, 8, 'the Pair is unchanged';
lives-ok { $t.hash<value> = 10 }, '.hash<k> = v on a Pair lives';

# An aggregate coerces to itself: the store goes into it.
my %h = a => 1;
my $x = %h;
%$x<a> = 2;
is %h<a>, 2, '%$hash<k> = v stores into the hash';
my @a = 1, 2;
my $y = @a;
@$y[0] = 7;
is @a[0], 7, '@$array[i] = v stores into the array';

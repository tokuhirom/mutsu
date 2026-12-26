use Test;

# An assignment to a sigilless parameter answers the container it is bound to,
# which an operator, a list and a Pair read after a later operand wrote it.

plan 14;

sub added(\a) { (a += 1) + (a += 1) }
is added(my $ = 1), 6, 'two compound assignments are operands of one operator';

sub assigned(\a) { (a = 5) + (a = 6) }
is assigned(my $ = 1), 12, 'two assignments';

sub stepped(\a) { (a = 5) ~ (a++) ~ (++a) ~ a }
is stepped(my $ = 1), '6577', 'an assignment and steps';

sub appended(\a) { (a ~= 'x') ~ (a ~= 'y') }
is appended(my $ = 1), '1xy1xy', 'a string that grows';

sub listed(\a) { my @l = (a += 1), (a += 1); @l }
is-deeply listed(my $ = 1), [3, 3], 'elements of a list';

sub returned(\a) { ((a += 1), (a += 1)) }
is returned(my $ = 1), (3, 3), 'elements of a returned list';

sub written(\a) { my $l = ((a += 1), 3); $l[0] = 7; a }
is written(my $ = 1), 7, 'the element writes the variable';

sub chosen(\a) { my $l = (1 ?? a !! 2, 3); $l[0] = 7; a }
is chosen(my $ = 1), 7, 'an arm of a conditional in a list';

sub defaulted(\a) { my $l = (a // 5, 3); a = 7; $l }
is defaulted(my $ = 1), (7, 3), 'the left side of // in a list';
is defaulted(my $), (5, 3), '... and the right side';

{
    my @a = 1, 2;
    is (@a[0] += 1) + (@a[0] += 1), 6, 'an array element';
    my %h = a => 1;
    is (%h<a> += 1) + (%h<a> += 1), 6, 'a hash entry';
}
{
    my $i = 0;
    my @a = 1, 2, 3;
    is (@a[$i++] += 1) + (@a[$i++] += 1), 5, 'a subscript is evaluated once';
    my int $n = 1;
    is ($n += 1) + ($n += 1), 5, 'a native variable answers its number';
}

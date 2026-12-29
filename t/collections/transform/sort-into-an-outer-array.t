# `@b = @a.sort` and `@b = @a.reverse` copy values, also where `@b` or `@a` is
# a variable of an enclosing scope or an attribute. Neither array's elements
# are the other's containers afterwards.
use Test;

plan 21;

my @a = 3, 1, 2;
my @b;
{
    @b = @a.sort;
    is @b.join(' '), '1 2 3', 'sort from a block';
    @b[0] = 9;
    is @a.join(' '), '3 1 2', 'the source keeps its elements';
    @a[1] = 7;
    is @b.join(' '), '9 2 3', 'and the copy its own';
}
sub again() { @b = @a.reverse; @b[0]++; }
again for ^3;
is @b.join(' '), '3 7 3', 'reverse from a sub';
is @a.join(' '), '3 7 2', 'the source of it';

sub self-sort() { @a = @a.sort }
is self-sort().join(' '), '2 3 7', 'an array sorted into itself';
is @a.join(' '), '2 3 7', 'holds the result';
{ @a = @a.reverse }
is @a.join(' '), '7 3 2', 'and reversed into itself';

my $x = 5;
my @bound = 9, 1;
@bound[2] := $x;
{ @b = @bound.sort }
$x = 0;
is @b.join(' '), '1 5 9', 'a bound element is copied by value';
is @bound.join(' '), '9 1 0', 'and stays bound';

my Int @typed;
{ @typed = @bound.sort }
is @typed.join(' '), '0 1 9', 'into a typed array';
is @typed.of, Int, 'which keeps its type';
throws-like { @typed = <b a>.Array.sort }, X::TypeCheck::Assignment, 'and refuses other values';
is (@typed = @bound.reverse).join(' '), '0 1 9', 'the value of the assignment';

{
    my $kept = @a.sort;
    $_ = 4 for @a.sort;
    is @a.join(' '), '4 4 4', 'a loop over a sort still writes the elements';
}

class Box {
    has @.items;
    has @!sorted;
    method settle() { @!sorted = @!items.sort; @!sorted[0] = 'x'; self }
    method flip() { @!items = @!items.reverse; self }
    method sorted() { @!sorted }
}
my $box = Box.new(items => (5, 4, 6));
$box.settle for ^3;
is $box.sorted.join(' '), 'x 5 6', 'an attribute into an attribute';
is $box.items.join(' '), '5 4 6', 'whose elements stay';
$box.flip;
is $box.items.join(' '), '6 4 5', 'reversed into itself';

our @package = 2, 1;
sub sort-package() { @package = @package.sort }
sort-package;
is @package.join(' '), '1 2', 'a package variable';

my @copy;
sub bind-it() { @copy := @a.sort.Array }
bind-it;
is @copy.elems, 3, 'a binding is no copy';
my @lists = [2, 1], [1, 2];
{ @b = @lists.sort }
@b[0][0] = 'shared';
is @lists[1][0], 'shared', 'nested arrays stay the same objects';

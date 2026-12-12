use Test;
use nqp;

# A variable's declared type is block-scoped at compile time: an inner
# untyped (or differently typed) redeclaration of an outer native `int`
# variable is read as its own declaration, and the outer one keeps its type
# after the block (#21120).

plan 8;

my int $x = 1;
{
    my $x = 9223372036854775807;
    is $x + 1, 9223372036854775808, 'an inner untyped $x does not wrap as a native int';
    is nqp::iscont_i($x), 0, 'nor is it a native int container';
}
is $x + 1, 2, 'the outer native $x after the block';
is nqp::iscont_i($x), 1, 'is still a native int container';

my int $y = 5;
{
    my Int $y = 2 ** 70;
    is $y + 1, 1180591620717411303425, 'an inner Int $y holds a big integer';
}
is $y, 5, 'the outer native $y is untouched';

my int $z = 3;
my $z2 = 0;
{ my int $w = 7; $z2 = $w + $z }
is $z2, 10, 'an inner native declaration still works';

my int $s = 9223372036854775807;
$s = $s + 1;
is $s, -9223372036854775808, 'a native int in the same scope still wraps';

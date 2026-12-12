use Test;
use nqp;

# A block that captures a native variable reads it with its declared type:
# arithmetic on it wraps at the int64 edge and `nqp::iscont_i` answers as it
# does outside (#21343). The block's own parameters and declarations shadow it.

plan 6;

my int $x = 9223372036854775807;
my &c = { $x + 1 };
is c(), -9223372036854775808, 'a captured native int wraps';
is { nqp::iscont_i($x) }(), 1, 'and is a native int container';

is -> $x { $x + 1 }(9223372036854775807), 9223372036854775808,
    'a pointy parameter of the same name is its own (boxed) variable';
is { $^x + 1 }(9223372036854775807), 9223372036854775808,
    'so is a placeholder parameter';

my int $y = 2;
is { my $y = 9223372036854775807; $y + 1 }(), 9223372036854775808,
    'an untyped declaration in the block shadows the captured native';

is-deeply (1, 2).map({ $x + $_ }).List, (9223372036854775808, 9223372036854775809),
    'mixing the captured native with a boxed topic does not wrap';

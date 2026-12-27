# An expression of a signature that names a parameter means the parameter,
# also when the module or the file has a variable of the same name.
use Test;

plan 16;

module Limits {
    my $low = 100;
    our $high = 100;
    my @list = 100, 200;

    sub named($x, :$low = 4, :$max = $low * 2) is export { $x + $max }
    sub named-our($x, :$high = 4, :$max = $high * 2) is export { $x + $max }
    sub positional($x, $low = 4, $max = $low * 2) is export { $x + $max }
    sub positional-our($x, $high = 4, $max = $high * 2) is export { $x + $max }
    sub renamed($x, :l(:$low) = 4, :$max = $low * 2) is export { $x + $max }
    sub listed(:@list = [1, 2, 3], :$n = @list.elems) is export { $n }
    sub in-block(:$low = 4, :$max = do { my $k = 2; $low * $k }) is export { $max }
    sub in-closure(:$low = 4, :&max = { $low * 2 }) is export { max() }
    sub constrained($low, $x where { $x > $low }) is export { "$low, $x" }
    sub other(:$x = $low, :$y = $high) is export { $x + $y }
    class Range is export {
        my $step = 100;
        method span(:$low = 4, :$step = 2, :$max = $low * $step) { $max }
    }
}
import Limits;

is named(1), 9, 'a named parameter, not the `my` of the package';
is named(1, :low(5)), 11, 'its argument';
is named-our(1), 9, 'a named parameter, not the `our` of the package';
is positional(1), 9, 'a positional parameter, not the `my`';
is positional(1, 5), 11, 'its argument';
is positional-our(1), 9, 'a positional parameter, not the `our`';
is renamed(1), 9, 'the variable of a renamed parameter';
is renamed(1, :l(5)), 11, 'its argument';
is listed(), 3, 'an array parameter';
is listed(:list[7, 8]), 2, 'its argument';
is in-block(), 8, 'from a `do` block';
is in-closure(), 8, 'from a block that is the default';
is constrained(5, 7), '5, 7', 'from a `where` clause';
dies-ok { constrained(5, 3) }, 'which refuses by the parameter';
is other(), 200, 'the variables of the package where no parameter has the name';
is Limits::Range.span, 8, 'a method';

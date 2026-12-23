use Test;

# Methods that hand out an Array's elements hand out their containers, so a
# loop over the result writes the Array.

plan 56;

sub after(&code, **@items) { my @a = @items; code(@a); @a }

is-deeply after({ .++ for @^a.rotate(1) }, 1, 2, 3), [2, 3, 4], 'rotate';
is-deeply after({ $_ = 9 for @^a.rotate(1).head(2) }, 1, 2, 3), [1, 9, 9], 'rotate, head';
is-deeply after({ .++ for @^a.skip(1) }, 1, 2, 3), [1, 3, 4], 'skip';
is-deeply after({ .++ for @^a.unique }, 1, 1, 2), [2, 1, 3], 'unique';
is-deeply after({ .++ for @^a.squish }, 1, 5, 7), [2, 6, 8], 'squish';
is-deeply after({ .++ for @^a.Slip }, 1, 2), [2, 3], 'Slip';
is-deeply after({ .++ for @^a.lazy }, 1, 2), [2, 3], 'lazy';
is-deeply after({ .++ for @^a.toggle(* < 2) }, 1, 2), [2, 2], 'toggle';

is-deeply after({ .++ for @^a.map({ $_ }) }, 1, 2), [2, 3], 'map({ $_ })';
is-deeply after({ .++ for @^a.map({ $_ if $_ > 1 }) }, 1, 2), [1, 3], 'map with a condition';
is-deeply after({ .++ for @^a.map({ if $_ > 1 { $_ } else { $_ } }) }, 1, 2), [2, 3], 'map with if/else';
is-deeply after({ .++ for @^a.map({ $_ > 1 ?? $_ !! $_ }) }, 1, 2), [2, 3], 'map with a ternary';
is-deeply after({ .++ for @^a.map(-> $y is rw { $y }) }, 1, 2), [2, 3], 'map with an rw parameter';
is-deeply after({ .++ for @^a.map({ $_ }).grep(* > 1) }, 1, 2), [1, 3], 'map, grep';
is-deeply after({ .++ for @^a.grep(* > 1).map({ $_ }) }, 1, 2), [1, 3], 'grep, map';
is-deeply after({ .++ for @^a.reverse.skip(1) }, 1, 2, 3), [2, 3, 3], 'reverse, skip';
is-deeply after({ for @^a.map({ $_ }) -> $x is rw { $x = 7 } }, 1, 2), [7, 7], 'an rw loop parameter';
is-deeply after({ for @^a.skip(1) <-> $x { $x = 7 } }, 1, 2), [1, 7], '<->';
is-deeply after({ .++ for @^a.map({ .[0] }) }, [1, 2], [3, 4]), [[2, 2], [4, 4]], 'map to an element';

is-deeply after({ .++ for reverse(@^a) }, 1, 2), [2, 3], 'reverse(@a)';
is-deeply after({ .++ for sort(@^a) }, 1, 2), [2, 3], 'sort(@a)';
is-deeply after({ .++ for unique(@^a) }, 1, 1), [2, 1], 'unique(@a)';
is-deeply after({ .++ for map({ $_ }, @^a) }, 1, 2), [2, 3], 'map(..., @a)';
is-deeply after({ .++ for (do for @^a { $_ }) }, 1, 2), [2, 3], 'do for';

{
    my %h = a => 1, b => 2;
    .++ for %h.map({ .value });
    is-deeply %h, %(a => 2, b => 3), 'the values of a Hash';
    .++ for %h.values.map({ $_ });
    is-deeply %h, %(a => 3, b => 4), '%h.values.map';
}
{
    my $x = 1;
    my $y = 2;
    .++ for ($x, $y).map({ $_ });
    is "$x $y", '2 3', 'the variables of a list literal';
}

# What is no container stays refused, and a reading loop changes nothing.
throws-like { my @a = 1, 2; .++ for @a.map({ $_ + 1 }) }, Exception, 'a computed value';
throws-like { my @a = 1, 2; .++ for @a.map(-> $y { $y }) }, Exception, 'a readonly parameter';
{
    my @a = 1, 2;
    my @seen;
    @seen.push($_) for @a.map({ $_ });
    @seen[0] = 9;
    is-deeply @a, [1, 2], 'pushed items are copies';
    is-deeply (.Str for @a.rotate(1)), ('2', '1'), 'a loop that reads';
}
{
    my @a = 1, 2, 3;
    my @order;
    for @a.map({ @order.push("map $_"); $_ }) { @order.push("body $_"); $_ = 0 }
    is-deeply @order, ['map 1', 'body 1', 'map 2', 'body 2', 'map 3', 'body 3'], 'the map stays lazy';
}

# The same lists as the target of a subscript used as an lvalue.
is-deeply after({ @^a.skip(1)[0] = 9 }, 1, 2, 3), [1, 9, 3], 'skip(1)[0] = 9';
is-deeply after({ (@^a.skip(1))[0] = 9 }, 1, 2, 3), [1, 9, 3], '(skip(1))[0] = 9';
is-deeply after({ @^a.map({ $_ })[0] = 9 }, 1, 2), [9, 2], 'map({ $_ })[0] = 9';
is-deeply after({ @^a.rotate(1)[0] = 9 }, 1, 2, 3), [1, 9, 3], 'rotate(1)[0] = 9';
is-deeply after({ @^a.unique[0] = 9 }, 1, 2), [9, 2], 'unique[0] = 9';
is-deeply after({ @^a.skip(1)[0, 1] = 8, 9 }, 1, 2, 3), [1, 8, 9], 'a slice';
is-deeply after({ @^a.skip(1)[0]++ }, 1, 2, 3), [1, 3, 3], 'postfix ++';
is-deeply after({ ++@^a.unique[1] }, 1, 2, 3), [1, 3, 3], 'prefix ++';
is-deeply after({ @^a.skip(1)[0] += 5 }, 1, 2, 3), [1, 7, 3], '+=';
is-deeply after({ my $x := @^a.skip(1)[0]; $x = 9 }, 1, 2, 3), [1, 9, 3], ':=';
is-deeply after({ $_ = 9 for @^a.skip(1)[0, 1] }, 1, 2, 3), [1, 9, 9], 'a loop over a slice';

# A method after one that already answers the containers when asked directly.
is-deeply after({ .++ for @^a.reverse.head(2) }, 3, 1, 2), [3, 2, 3], 'reverse, head';
is-deeply after({ .++ for @^a.reverse.tail(2) }, 3, 1, 2), [4, 2, 2], 'reverse, tail';
is-deeply after({ .++ for @^a.reverse.reverse }, 3, 1, 2), [4, 2, 3], 'reverse, reverse';
is-deeply after({ .++ for @^a.reverse.map({ $_ }) }, 3, 1, 2), [4, 2, 3], 'reverse, map';
is-deeply after({ .++ for @^a.reverse.sort }, 3, 1, 2), [4, 2, 3], 'reverse, sort';
is-deeply after({ .++ for @^a.sort.skip(1) }, 3, 1, 2), [4, 1, 3], 'sort, skip';
is-deeply after({ .++ for @^a.sort.grep(* > 1) }, 3, 1, 2), [4, 1, 3], 'sort, grep';
is-deeply after({ .++ for @^a.list.skip(1) }, 3, 1, 2), [3, 2, 3], 'list, skip';
is-deeply after({ .++ for @^a.list.map({ $_ }) }, 3, 1, 2), [4, 2, 3], 'list, map';
is-deeply after({ .++ for @^a.eager.rotate(1) }, 3, 1, 2), [4, 2, 3], 'eager, rotate';
is-deeply after({ .++ for @^a.cache.unique }, 3, 1, 2), [4, 2, 3], 'cache, unique';
throws-like { my @a = 1, 2; .++ for @a.list.List }, Exception, 'the List of an Array holds values';
throws-like { my @a = 1, 2; .++ for @a.eager.List }, Exception, 'eager, List';

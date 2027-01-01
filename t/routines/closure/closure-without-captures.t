use Test;

# Blocks that name no variable from outside compute without a call frame, in
# a loop over a short array as well as in a built-in that calls them.

plan 39;

my @i = 1, 2, 3, 4;
my @n = 1e0, 2.5e0, -3e0;
my @m = 1, 2.5, "3", 4e0, True;

for 1, 2 -> $round {
    is-deeply @i.map({ $_ + 1 }).List, (2, 3, 4, 5), "Ints, round $round";
    is-deeply @n.map({ $_ * 2 }).List, (2e0, 5e0, -6e0), "Nums, round $round";
    is-deeply @m.map({ $_ + 1 }).List, (2, 3.5, 4, 5e0, 2), "a mix of types, round $round";
    is-deeply @i.grep({ $_ > 2 }).List, (3, 4), "a comparison in .grep, round $round";
    is-deeply @i.map({ $_ > 2 }).List, (False, False, True, True), "a comparison in .map, round $round";
    is-deeply @i.first({ $_ %% 2 }), 2, ".first, round $round";
    is-deeply @i.map({ $_ if $_ > 2 }).List, (3, 4), "no value for a false condition, round $round";
    is-deeply @i.sort({ 0 - $_ }).List, (4, 3, 2, 1), ".sort, round $round";
    is-deeply @i.map({ 5 }).List, (5, 5, 5, 5), "a constant, round $round";
}

is-deeply (9223372036854775807, 1).map({ $_ + 1 }).List, (9223372036854775808, 2), 'a sum past the machine range';
is-deeply (1, 2, 0).map({ $_ % 2 }).List, (1, 0, 0), 'a remainder';
is-deeply @i.reduce({ $^a * 1e0 + $^b }), 10e0, 'two placeholders';

{
    my @r = @i.map({ $_ });
    @r[0] = 42;
    is-deeply @i, [1, 2, 3, 4], 'a stored result has containers of its own';
}
{
    my @a = 1, 2, 3;
    $_ = 9 for @a.map({ $_ });
    is-deeply @a, [9, 9, 9], 'a block that answers its topic hands on the element';
}
{
    my class P { method Numeric { 7 } }
    my @r = (P.new, 2).map({ $_ + 1 });
    is-deeply @r, [8, 3], 'an object is asked for its number';
}
{
    my $warned = 0;
    my @r;
    {
        CONTROL { when CX::Warn { $warned++; .resume } }
        @r = (Any, 2).map({ $_ + 1 });
    }
    is-deeply @r, [1, 3], 'an undefined element counts as 0';
    is $warned, 1, 'and warns';
}
{
    my @a = 1 .. 40;
    is-deeply @a.map({ my $y = $_ + 1; $y * 2 }).List, (4, 6 ... 82).List, 'a variable of its own over a longer array';
    my @r = @a.map({ my $y = $_ * 2; $y });
    @r[0]++;
    is-deeply @r[^3], (3, 4, 6), 'each answer is its own container';
}
{
    my &f = { $_ > 2 };
    is-deeply (f(1), f(3), f(2.5), f("7")), (False, True, True, True), 'called directly';
}
{
    my @a = 1, 2, 3, 4;
    my @r = @a.map({ last if $_ > 2; $_ + 1 });
    is-deeply @r, [2, 3], 'a loop control in the block';
}
is-deeply (1 | 2, 3).map({ ?($_ == 2) }).List, (True, False), 'a junction';
is-deeply (1, 2, 3).map(* + 1).List, (2, 3, 4), 'a WhateverCode';
is-deeply (1, 2).map(-> $x { $x - 1 }).List, (0, 1), 'a parameter of its own';
is-deeply (1, 2).map(-> $x { -> $y { $y + 1 } }).map({ $_(1) }).List, (2, 2), 'a block that makes one';

# A block that answers its parameter answers the parameter's container.
{
    my &f = -> $x { $x };
    is f(5).VAR.^name, 'Scalar', 'a parameter is answered in its container';
    is f(5).VAR.^name, 'Scalar', '... on the next call too';
    dies-ok { f(5) = 6 }, '... which is read-only';
    my &g = -> $x { my $y = $x + 1; $x };
    is g(5).VAR.^name, 'Scalar', 'after a variable of the body';
    my &h = -> $x { $x + 1 };
    is h(5).VAR.^name, 'Int', 'a computed value has none';
}

use lib 't/lib';
use Test;
use BoundToOwnArray;

# `my @l := @a` in a routine of a module binds the module's array. The
# variable `@a` of the program is another one.

plan 13;

my @a = "p";
my %h = p => 1;
binds;
@a.push("x");
is-deeply @a, ["p", "x"], "a bind leaves the program's array alone";
is-deeply @BoundToOwnArray::a, [10, 20], "... and the module's";

is binds-and-temps, 1, 'temp of the array that is bound';
@a.push("y");
is-deeply @a, ["p", "x", "y"], "... is not the program's";
is-deeply @BoundToOwnArray::a, [10, 20, 5], '... and ends with the routine';

is-deeply binds-and-fills, (3, 4), 'an assignment after the bind is seen through it';
binds-in-a-block;
@a.push("z");
is-deeply @a, ["p", "x", "y", "z"], 'a bind in a block';
is-deeply @BoundToOwnArray::a, [7, 4], '... stores to the element of the module';

is-deeply binds-a-hash, Map.new((b => 2)), 'a hash';
%h<x> = 1;
is-deeply %h, { p => 1, x => 1 }, "... of the module, not the program's";

{
    my @m = "p";
    my &c = { @m };
    is-deeply binds-the-files, (7, 2, 8), "the file's own array beside one that a closure of the caller took";
    is in-a-closure, 4, '... also bound in a closure';
    is-deeply @m, ["p"], "... leaves the caller's alone";
}

use Test;

# `minmax` over a Range keeps the endpoints as they were written (RakuLaws,
# S32-list/minmax).

plan 4;

is (<42>, <42.0>).minmax.raku, 'IntStr.new(42, "42")..RatStr.new(42.0, "42.0")', 'the allomorphs of a list';
is ([<42>, <42>].minmax minmax [<42.0>, <42.0>].minmax).raku,
    'IntStr.new(42, "42")..RatStr.new(42.0, "42.0")', 'the allomorphs of two ranges';
is ([minmax] [<42>, <42>].minmax, [<42.0>, <42.0>].minmax, [].minmax).raku,
    'IntStr.new(42, "42")..RatStr.new(42.0, "42.0")', 'an empty range takes no part';
is ((<1>..<3>) minmax 7).raku, 'IntStr.new(1, "1")..7', 'one end from a range, one from a number';

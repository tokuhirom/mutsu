use v6;
use Test;
use nqp;

# A declared `my %h` / `my @a` carries a descriptor name (`.VAR.name`) that
# the type-check memo used to refuse, so every `nqp::istype` on it took the
# full check. The memo now keys it like an unnamed container; the answers
# below must not depend on which path decided them, and repeating each check
# exercises the memoized answer.

plan 30;

my %h = a => 1, b => 2;
my @a = 1, 2, 3;
my $l = (1, 2);

for ^2 -> $round {
    ok  nqp::istype(%h, Hash),        "round $round: named hash is a Hash";
    ok  nqp::istype(%h, Map),         "round $round: named hash is a Map";
    ok  nqp::istype(%h, Associative), "round $round: named hash does Associative";
    nok nqp::istype(%h, Positional),  "round $round: named hash is not Positional";
    nok nqp::istype(%h, Str),         "round $round: named hash is not a Str";
    ok  nqp::istype(@a, Array),       "round $round: named array is an Array";
    ok  nqp::istype(@a, List),        "round $round: named array is a List";
    ok  nqp::istype(@a, Positional),  "round $round: named array does Positional";
    nok nqp::istype(@a, Associative), "round $round: named array is not Associative";
    nok nqp::istype(@a, Int),         "round $round: named array is not an Int";
}

# The same checks through smartmatch and a typed parameter.
ok %h ~~ Hash, 'named hash smartmatches Hash';
nok %h ~~ Array, 'named hash does not smartmatch Array';
ok @a ~~ Positional, 'named array smartmatches Positional';
sub takes-assoc(Associative $x) { $x.elems }
is takes-assoc(%h), 2, 'named hash binds to an Associative parameter';

# Itemized containers still key apart from bare ones.
ok  nqp::istype($l, List), 'itemized list is a List';
my %outer = inner => { x => 1 };
ok  nqp::istype(%outer<inner>, Hash), 'a hash held in a hash element is a Hash';

# The descriptor name itself is untouched by the type checks.
is %h.VAR.name, '%h', 'named hash keeps its .VAR.name';
is @a.VAR.name, '@a', 'named array keeps its .VAR.name';

# A typed container is still checked in full.
my Int %ti = a => 1;
ok nqp::istype(%ti, Hash), 'typed named hash is a Hash';
nok nqp::istype(%ti, Str), 'typed named hash is not a Str';

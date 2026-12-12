use Test;

# `Regex.Bool` is a method row (ADR-21132 D4): it matches the regex against
# the topic of the scope the literal was written in, however it is reached.
plan 14;

$_ = "foo";
ok /foo/.Bool, '.Bool matches $_';
nok /bar/.Bool, '.Bool fails on no match';
ok /foo/.so, '.so asks Bool';
nok /foo/.not, '.not asks Bool';

my $re = /oo/;
ok $re.Bool, 'through a variable';

given "xyz" {
    ok /y/.Bool, 'inside given: the given topic';
    ok $re.Bool, 'a regex captured outside keeps its own topic';
    nok /q/.so, 'inside given: no match';
}

my &f = { /foo/ };
ok so(f("foo")), 'a regex in a block matches the block topic';
nok f("bar").Bool, 'and fails on it';

ok Regex.^can("Bool"), 'Regex.^can sees Bool';
ok /a/.^find_method("Bool")(/f/), 'through .^find_method';
my $name = "Bool";
ok /o/."$name"(), 'through a computed name';

ok Regex.^lookup("Bool").defined, '.^lookup finds Regex.Bool';

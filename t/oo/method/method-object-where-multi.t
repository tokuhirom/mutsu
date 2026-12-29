use Test;

# A multi method called through its method object, from one place, with
# arguments of one type that different `where` clauses accept.

plan 5;

class M {
    multi method f(Int $i where * < 0)   { "negative $i" }
    multi method f(Int $i where * > 100) { "large $i" }
    multi method f(Int $i)               { "plain $i" }
}
my $object = M.new;
my $method = M.^find_method('f');
my @arguments = 1, -1, 200, 2, -2, 300;
my $expected = 'plain 1|negative -1|large 200|plain 2|negative -2|large 300';

is @arguments.map({ $object.$method($_) }).join('|'), $expected, '$obj.$method(...)';
is @arguments.map({ $method($object, $_) }).join('|'), $expected, '$method($obj, ...)';
is @arguments.map({ $object.f($_) }).join('|'), $expected, 'the plain call';

class Many {
    multi method g(Int $i where * == 1) { 'one' }
    multi method g(Int $i where * == 2) { 'two' }
    multi method g(Int $i where * == 3) { 'three' }
    multi method g(Int $i where * == 4) { 'four' }
    multi method g(Int $i where * == 5) { 'five' }
    multi method g(Int $i where * == 6) { 'six' }
    multi method g(Int $i)              { 'other' }
}
my $many = Many.new;
my $g = Many.^find_method('g');
is (|(1 .. 7), |(1 .. 7)).map({ $many.$g($_) }).join(' '),
    'one two three four five six other one two three four five six other',
    'more clauses than are remembered';

multi sub helper(Int $i where * < 0) { 'below' }
multi sub helper(Int $i) { 'not below' }
is (1, -1, 1).map({ helper($_) }).join(' '), 'not below below not below', 'a multi sub';

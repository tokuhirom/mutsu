use v6.d;
use Test;

# `.rotor` of an Array that a scalar holds takes the Array's elements, not the
# Array as one item (Graph::TriangularGrid).

plan 10;

my $x = [1, 2, 3];
my @t = $x.rotor(1);
is-deeply @t.map(*.List).List, ((1,), (2,), (3,)), 'rotor(1)';
@t = $x.rotor(2 => -1);
is @t.elems, 2, 'rotor(2 => -1)';
@t = $x.rotor(2, :partial);
is-deeply @t.map(*.List).List, ((1, 2), (3,)), ':partial';
@t = $x.values.rotor(1);
is @t.elems, 3, '.values.rotor';
@t = $x.batch(2);
is @t.elems, 2, 'batch';

my @cells = [1, 2, 3], [4, 5, 6];
is-deeply @cells.map({ my @p = $_.rotor(2 => -1); @p.elems }).List, (2, 2), 'a topic in map';
is-deeply @cells.map(-> $c { my @p = $c.rotor(1); @p.elems }).List, (3, 3), 'a parameter';
for @cells[0] { my @p = .rotor(1); is @p.elems, 3, 'a topic in for' }

my %h = a => [1, 2, 3, 4];
my @p = %h<a>.rotor(2);
is @p.elems, 2, 'a hash value';

$_ = 0 for flat $x.rotor(1).map(*.flat);
is-deeply $x.elems, 3, 'the Array keeps its elements';

use Test;

# `.first` and `.grep` with a plain string or integer read the elements
# without giving each a container.
plan 31;

my @a = <a b c b>;
is @a.first('b'), 'b', 'a string';
is @a.first('b', :k), 1, ':k';
is @a.first('b', :k, :end), 3, ':k :end';
is-deeply @a.first('b', :p), (1 => 'b'), ':p';
is-deeply @a.first('b', :kv).List, (1, 'b'), ':kv';
nok @a.first('x').defined, 'no such string';
nok @a.first('x', :end).defined, 'none from the end';
my $e := @a.first('b');
$e = 'z';
is-deeply @a, ['a', 'z', 'c', 'b'], 'the answer is the container of the element';
my $from-end := @a.first('b', :end);
dies-ok { $from-end = 'y' }, 'with :end it is the value';
is (1, 2, 3).first(2, :k), 1, 'an integer in a List';
is [1, 2, 3, 2].first(2, :k, :end), 3, 'an integer from the end';

# Other elements between.
is (1, 'b', 2.0, 2).first(2, :k), 2, 'a Rat equal to the integer';
is (1, 2, 'b').first('2', :k), 1, 'an integer whose text is the string';
is ('a', 5, 'c').first('c', :k), 2, 'an integer before the string';
is ('a', 5, 'c').first('a', :k, :end), 0, 'and from the end';
is <1 2 3>.first(2, :k), 1, 'an allomorph and an integer';
is <1 2 3>.first('3', :k), 2, 'an allomorph and a string';
is ('1.0', 1).first(1, :k), 0, 'a string that is the number';
is (True, 1).first(1, :k), 0, 'a Bool';
my @holes; @holes[3] = 'd';
is @holes.first('d', :k), 3, 'an array with holes';
my Str @typed = 'p', 'q';
is @typed.first('q', :k), 1, 'a typed array';
my int @native = 4, 5, 6;
is @native.first(6, :k), 2, 'a native array';
is ('a', ('b', 'c'), 'b').first('b', :k), 2, 'a list among them';
is (2 ** 70, 3).first(3, :k), 1, 'a big integer among them';
is (3, 2 ** 70).first(2 ** 70, :k), 1, 'a big integer wanted';
my $junction = 'a' | 'b';
is ($junction, 'q').first('q', :k), 1, 'a junction among them';
class Own { method Str { 'own' } }
is (Own.new, 'own').first('own', :k), 0, 'an object with that text';
class Num5 { method Numeric { 5 } }
is (Num5.new, 5).first(5, :k), 0, 'an object with that number';

is-deeply @a.grep('z').List, ('z',), '.grep with a string';
is-deeply (1, '1', 2, 1.0).grep(1, :k).List, (0, 1, 3), '.grep with an integer';
$_ .= uc for @a.grep('c');
is-deeply @a, ['a', 'z', 'C', 'b'], '.grep answers containers';

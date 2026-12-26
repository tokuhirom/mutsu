use Test;

# An enum value matches what its number matches, wherever it is the matcher.

enum Ix <Free External Embedded>;
enum Other <c d>;
enum Named (x => 'one', y => 'two');

multi f($t where Ix::External) { 'ext' }
multi f($t where Embedded) { 'emb' }
is f(1), 'ext', 'a number in a parameter\'s `where`';
is f(2), 'emb', '... the next candidate';
is f(1.0), 'ext', '... a Rat';
is f(External), 'ext', '... the enum value itself';

multi k(:$t! where Ix::External) { 'named' }
is k(t => 1), 'named', 'a named parameter';
multi h($t where 1) { 'one' }
is h(External), 'one', 'an enum value against a number';

is-deeply (0, 1, 2).grep(External).List, (1,), '.grep';
is-deeply (0, 1, 2).first(Embedded), 2, '.first';
is (d,).grep(External).elems, 1, 'a value of another enum with the number';
is ("External",).grep(External).elems, 0, 'the name of the value is no match';
is ("one", "two").grep(x).elems, 1, 'an enum of strings matches its string';
is ("x",).grep(x).elems, 0, '... and not its name';
is (Int, Any).grep(External).elems, 0, 'a type object is no match';

class N { method Numeric { 1 } }
is (N.new,).grep(External).elems, 1, 'an object with a Numeric';

done-testing;

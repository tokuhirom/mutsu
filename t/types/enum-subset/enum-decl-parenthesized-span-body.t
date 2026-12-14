use Test;

# #22136: an enum whose body is a single parenthesized range makes one value
# per element, as rakudo iterates the body as a list. A range INSIDE a list
# body stays one (stringified) key.

plan 9;

enum E3 ('S'..'U');
is U.WHAT.raku, 'E3', 'a name from a range body is a value of the enum';
is E3.enums.keys.sort.join(','), 'S,T,U', 'a Str range body makes one key per element';
is-deeply (S, T, U).map(*.Int).List, (0, 1, 2), 'the values count up from 0';

enum E4 (1..3);
is E4.enums.sort(*.value).map(*.key).join(','), '1,2,3', 'an Int range body makes one key per element';

constant R = 'a'..'c';
enum E5 (R);
is E5.enums.keys.sort.join(','), 'a,b,c', 'a range constant body is iterated too';
is c.Int, 2, 'the last element gets the last value';

enum E6 (5..^8);
is E6.enums.sort(*.value).map(*.key).join(','), '5,6,7', 'an end-exclusive range body';

enum E7 ('p', 'q'..'r');
is E7.enums.keys.sort.join('|'), 'p|q r', 'a range inside a list body stays one key';

enum E8 (|('x'..'y'), 'z');
is E8.enums.keys.sort.join(','), 'x,y,z', 'a slipped range still spills';

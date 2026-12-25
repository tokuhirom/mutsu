use Test;

# An enum's value is a whole term: the `max` after it is the infix, not a
# routine the value is called with (#24117).

enum Size (S => 2, L => 5);
enum Letter <a b>;

is (S max 3), 3, 'a value max a number';
is (L max 3), L, 'and the other way round';
is (S min 1), 1, 'min';
is (S minmax 3).raku, 'Size::S..3', 'minmax';
is (S max(3)), 3, 'a parenthesis is the operand';
is (a max b), b, 'two values';
is (S, 3).max, 3, 'a value in a list is its number';
is (3, S, 2.5).sort.List, (S, 2.5, 3), 'and is sorted by it';
is (S, 'a').max, 'a', 'beside a string it is its name';

done-testing;

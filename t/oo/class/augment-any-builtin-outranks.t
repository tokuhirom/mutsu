use Test;
use MONKEY-TYPING;

# A method augmented onto `Any` is not called on a built-in type that
# declares a method of that name itself, or inherits one from a built-in
# class between it and `Any` (#19815). Expected values are rakudo's.

plan 8;

augment class Any { method key() { "any-key" } }
augment class Any { method chars() { 99 } }
augment class Any { method only-on-any() { "added" } }

my $p = a => 1;
is $p.key, 'a', "Pair's own key outranks an augmented Any.key";
is (b => 2).key, 'b', '... on a literal Pair too';
is Pair.^find_method("key").package.^name, 'Pair', '^find_method finds Pair.key';
is "abc".chars, 3, "Str's own chars outranks an augmented Any.chars";
is 5.chars, 1, "Cool's chars outranks it for an Int";
is [1, 2].only-on-any, 'added', 'a method no built-in declares is still found on Any';
is Any.key, 'any-key', 'the augmented method answers for Any itself';

class Mine { }
is Mine.new.key, 'any-key', 'a user class with no key of its own gets the augmented one';

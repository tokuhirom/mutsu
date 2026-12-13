use Test;
use MONKEY-TYPING;

plan 5;

# A method an `augment class Pair` adds reads the pair's own `$!key` and
# `$!value` (Duo's `multi method Duo(Pair:D:) { Duo.new($!key, $!value) }`).

augment class Pair {
    method key-and-value() { $!key ~ '/' ~ $!value }
    multi method pick-key(Pair:U:) { 'type' }
    multi method pick-key(Pair:D:) { $!key }
    method raw-value() { $!value }
}

my \p = 1 => 2;
is p.key-and-value, '1/2', 'a sigilless-bound Pair';
is (a => 3).key-and-value, 'a/3', 'a Pair literal with a Str key';
is p.pick-key, 1, 'a :D multi candidate reads $!key';
is Pair.pick-key, 'type', 'the :U candidate still takes the type object';
is-deeply (x => [1, 2]).raw-value, [1, 2], '$!value keeps the value as is';

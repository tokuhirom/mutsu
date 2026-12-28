use Test;

# An object that does Iterable compares by its elements with another Iterable.
plan 6;

class H does Iterable { method iterator { (3, 4).iterator } }
class I does Iterable { method iterator { (3, 5).iterator } }
is H.new cmp H.new, Same, 'the same elements';
is H.new cmp I.new, Less, 'a lesser element';
is H.new cmp (3, 4), Same, 'an object and a List';
is (3, 5) cmp H.new, More, 'a List and an object';

class L does Iterable {
    method iterator { (1, 2, 3).iterator }
    method list { (1, 2, 3) }
}
like L.new.Str, /^ 'L<' \d+ '>' $/, '.Str of an object with its own list';
is ~L.new.Stringy.substr(0, 2), 'L<', '.Stringy, too';

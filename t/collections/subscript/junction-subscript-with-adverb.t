use v6;
use Test;

# An adverb on a subscript with a Junction (#25263). Between `[ ]` the whole
# subscript threads; between `{ }` the Junction is one key.

plan 36;

my @a = 1, 2, 3;
is-deeply (@a[any(0, 9)]:exists).raku, 'any(Bool::True, Bool::False)', '[ ]:exists';
is (@a[any(0, 9)]:!exists).raku, 'any(Bool::False, Bool::True)', '[ ]:!exists';
is (@a[any((0, 1), 2)]:exists).raku, 'any((Bool::True, Bool::True), Bool::True)',
    'a list in the junction is a slice';
is (@a[any(0, 9)]:exists:kv).raku, 'any((0, Bool::True), ())', '[ ]:exists:kv';
is (@a[any(0, 9)]:k).raku, 'any(0, ())', '[ ]:k';
is (@a[any(0, 9)]:v).raku, 'any(1, ())', '[ ]:v';
is (@a[any(0, 9)]:kv).raku, 'any((0, 1), ())', '[ ]:kv';
is (@a[any(0, 9)]:p).raku, 'any(0 => 1, ())', '[ ]:p';
is (@a[any(0, 9)]:!kv).raku, 'any((0, 1), (9, Any))', '[ ]:!kv';
is (@a[any(*-1, 0)]:k).raku, 'any(2, 0)', 'an index counted from the end';
is ((1, 2, 3)[any(0, 1)]:kv).raku, 'any((0, 1), (1, 2))', 'a List';
{
    my @x = @a;
    is (@x[any(0, 2)]:delete:kv).raku, 'any((0, 1), (2, 3))', '[ ]:delete:kv answers what it removed';
    is-deeply @x.elems, 2, 'and removes it';
}

my %h = a => 1, b => 2, c => 3;
is (%h{any('a', 'z')}:k).raku, 'any("a", "z")', '{ }:k is the junction';
is (%h{any('a', 'z')}:kv).raku, '(any("a", "z"), any(1, Any))', '{ }:kv';
is (%h{any('a', 'z')}:p).raku, 'any("a", "z") => any(1, Any)', '{ }:p';
is (%h{any('a', 'z')}:v).raku, 'any(1, Any)', '{ }:v';
is-deeply (%h{all('a', 'z')}:kv), (), 'a key that does not exist as a whole';
is (%h{all('a', 'b')}:kv).raku, '(all("a", "b"), all(1, 2))', 'one that does';
is (%h{all('a', 'z')}:!kv).raku, '(all("a", "z"), all(1, Any))', '{ }:!kv keeps it';
is (%h{none('y', 'z')}:k).raku, 'none("y", "z")', 'a none junction';
is (%h{any('a', 'z')}:exists:kv).raku, '(any("a", "z"), Bool::True)', '{ }:exists:kv';
is (%h{any('a', 'z')}:exists:p).raku, 'any("a", "z") => Bool::True', '{ }:exists:p';
is-deeply (%h{any('a', 'z')}:exists), True, '{ }:exists is a Bool';
is (%h{'a', any('b', 'z')}:kv).raku, '("a", 1, any("b", "z"), any(2, Any))', 'a junction in a slice';
is (any({ a => 1 }, { b => 2 })<a>:k).raku, 'any("a", ())', 'a junction of hashes';

sub removing($what, &remove, $answer, $left) {
    my %x = %h;
    is remove(%x).raku, $answer, "$what answers";
    is %x.keys.sort.join(' '), $left, "$what leaves the rest";
}
removing ':delete:k', { %^x{any('a', 'c')}:delete:k }, 'any("a", "c")', 'b';
removing ':delete:v', { %^x{any('a', 'c')}:delete:v }, 'any(1, 3)', 'b';
removing ':delete:kv of a key that is not there', { %^x{all('a', 'z')}:delete:kv }, '()', 'a b c';
removing ':delete:p', { %^x{any('a', 'z')}:delete:p }, 'any("a", "z") => any(1, Any)', 'b c';
removing ':delete of a slice', { %^x{'a', any('b', 'z')}:delete }, '(1, any(2, Any))', 'c';

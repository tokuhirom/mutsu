use Test;

# A `=data` block with a `:key` is a value of the Hash part of `$=data`. The key
# is the one written: docs/rakudo-divergences.md C26 (#24238).

plan 7;

=begin data :key<colors>
red
green
=end data

=for data :key("a b")
quoted

=data plain

is $=data<colors>, "red\ngreen", ':key<colors>';
is $=data{'a b'}, 'quoted', ':key("a b")';
is $=data[0], 'plain', 'a block without a key is an element';
nok $=data[1].defined, '... and one with a key is none';
is $=data.keys.sort.join('|'), 'a b|colors', '.keys';
ok $=data<colors>:exists, ':exists';
nok $=data<nope>:exists, '... of a key no block has';

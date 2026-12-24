use Test;

# A `$_` or `$^x` in a hash subscript belongs to the braces around the
# subscript, so `{ k => %h{$_} }` is a block and not a hash.

plan 9;

my %h = a => 1, b => { c => 2 };

is-deeply <a>.map({ k => %h{$_} }).List, (k => 1,), 'the topic as the key of a subscript';
is-deeply ('a',).map({ k => %h{$_}, j => 5 })[0].List, (k => 1, j => 5), 'with a second pair';
is-deeply ('a',).map({ k => %h{$_}.succ }).List, (k => 2,), 'with a method call after it';
is-deeply ('c',).map({ k => %h<b>{$_} }).List, (k => 2,), 'after another subscript';
is-deeply ('a',).map({ k => %h.{$_} }).List, (k => 1,), 'with a dot';
is-deeply ('a',).map({ k => %h{$^x} }).List, (k => 1,), 'a placeholder as the key';
is-deeply ('a',).map({ k => "%h{$_}" }).List, (k => '1',), 'in a string';

$_ = 'a';
isa-ok { k => %h{ (1, 2).map: { $_ } } }, Hash, 'the topic of a block inside the subscript is its own';
isa-ok { k => (1, 2).map({ $_ }) }, Hash, 'and so is that of any other inner block';

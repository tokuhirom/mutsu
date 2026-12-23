use Test;

# An IterationBuffer is not Iterable: the methods of Any that read `self.list`
# see it as one item, those that read `self.iterator` its elements (#23389).

plan 21;

sub b { my \b = IterationBuffer.new; b.push($_) for 1, 2, 3; b }
sub refused(&code) { my $m; { code(); CATCH { default { $m = .message } } }; $m }
my $few = 'Too few positionals passed; expected 2 arguments but got 1';

is refused({ b.reduce(* + *) }), $few, '.reduce has one item';
is refused({ reduce(* + *, b) }), $few, 'and so has reduce()';
is b.produce(* + *).elems, 1, '.produce';
is b.list.elems, 1, '.list';
is b.Array.elems, 1, '.Array';
is b.reverse.elems, 1, '.reverse';
is b.pairs.elems, 1, '.pairs';
is b.keys, (0,), '.keys';
is b.kv.elems, 2, '.kv';
is b.end, 0, '.end';
like b.join('-'), /^ 'IterationBuffer<' \d+ '>' $/, '.join';

is b.elems, 3, '.elems';
is b.head, 1, '.head';
is b.tail, 3, '.tail';
is b.sum, 6, '.sum';
is b.map({ $_ + 1 }), (2, 3, 4), '.map';
is b.List, (1, 2, 3), '.List';

# A list of one item calls the reducer with that item.
is refused({ (1,).reduce({ $^a + $^b }) }), $few, 'a block that needs two items';
sub any-number(*@a) { "f:@a[]" }
is (5,).reduce(&any-number), 'f:5', 'a routine that takes one item is called with it';
is (1, 2, 3).reduce(&any-number), 'f:f:1 2 3', 'and with two at a time otherwise';
is (3,).reduce(&infix:<+>), 3, 'an operator answers the item';

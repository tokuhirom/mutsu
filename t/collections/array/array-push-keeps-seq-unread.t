use Test;

# `push` and `unshift` store a Seq as one element without reading it, and so do
# `append` and `prepend` with more than one argument.
# https://github.com/tokuhirom/mutsu/issues/23287

plan 16;

my $ran = 0;
sub s { (1, 2).map({ $ran++; $_ * 10 }) }
sub ran-by(&code) { $ran = 0; code(); $ran.Int }

my @a;
is ran-by({ @a.push(s()) }), 0, 'push';
is @a.elems, 1, '... adds one element';
is @a[0].sum, 30, '... which reads its Seq later';
is ran-by({ @a.push(s(), 1) }), 0, 'push of several arguments';
is ran-by({ @a.unshift(s()) }), 0, 'unshift';
is ran-by({ @a.append(s(), 1) }), 0, 'append of several arguments';
is ran-by({ @a.prepend(s(), 1) }), 0, 'prepend of several arguments';
is ran-by({ @a.append(s()) }), 2, 'append of a lone Seq reads it';
is @a[*-1], 20, '... and adds its elements';

class Q { has @.x }
my $q = Q.new;
is ran-by({ $q.x.push(s()) }), 0, 'push to an attribute';
is $q.x[0].List, (10, 20), '... keeps the elements';

class A is Array { }
my $s = A.new;
is ran-by({ $s.push(s()) }), 0, 'push to an Array subclass';
is ran-by({ $s.unshift(s()) }), 0, 'unshift to an Array subclass';
is ran-by({ $s.append(s(), 1) }), 0, 'append of several arguments to an Array subclass';
is ran-by({ A.new(s(), 1) }), 0, 'new of an Array subclass with several arguments';
is ran-by({ List.new(s()) }), 0, 'List.new';

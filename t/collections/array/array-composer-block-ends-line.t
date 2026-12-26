use Test;

# Inside `[ ]`, as between statements, a `}` that ends its line ends the
# statement: the next line opens another one, whose value is an element.

plan 9;

is-deeply [
    a => { x => 1 }
    b => { y => 2 }
], [a => {:x(1)}, b => {:y(2)}], 'pairs whose value is a hash';

is-deeply [ { x => 1 }
    { y => 2 }   # a comment
    3
], [{:x(1)}, {:y(2)}, 3], 'hashes';

is-deeply [ 1, { x => 1 }
    2 ], [(1, {:x(1)}), 2], 'a line with a comma is one element';

is-deeply [ do { 1 }
    2 ], [1, 2], 'do block';

is-deeply [ if 1 { 5 }
    6 ], [5, 6], 'if statement';

is [ -> { 1 }
    sub { 2 }
    3 ].elems, 3, 'pointy block and sub';

is [ { x => 1 }
].raku, [ { x => 1 } ].raku, 'the closing bracket on the next line';

$_ = 'topic';
is-deeply [ { x => 1 }
    .chars ], [{:x(1)}, 5], 'a method call on the topic opens the next statement';

throws-like "[ 1\n 2 ]", X::Syntax::Confused, 'a line that ends otherwise is refused';

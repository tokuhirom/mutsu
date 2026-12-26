use v6;
use Test;

# The topic of `given v` is what the sigilless `v` is bound to: the value when
# it has no container (#24544).

plan 8;

my @l := (1, 2, 3, 4);
is +@l.grep(-> $k, \v { .VAR.^name ne .^name given v }), 0, 'items of a list';
is-deeply (1, 'a').map(-> \k, \v { .VAR.^name given v }).List, ('Str',), 'a map callback';
is-deeply (1,).map(-> \v { given v { .VAR.^name } }).List, ('Int',), 'the block form';
my &c = -> \k, \v { .VAR.^name given v };
is c(1, 2), 'Int', 'a pointy block called with a value';
my $x = 2;
is c(1, $x), 'Scalar', '... and with a variable';
my @a = 1, 2;
is-deeply @a.map(-> \k, \v { .VAR.^name given v }).List, ('Scalar',), 'elements of an array';
is c(1, $(1, 2)), 'Scalar', 'an itemized list';
@a.map(-> \k, \v { $_ = 7 given v }).sink;
is-deeply @a, [1, 7], 'an assignment to the topic writes the element';

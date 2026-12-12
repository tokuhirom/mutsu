use Test;

# A slice index whose elements arrive in their variables' containers
# (`$o[($p,)]`, a sub's `@s` bound to `($p,)`) indexes a user `Positional`
# through its `AT-POS`, as a literal index does. The container element was
# classified as a key, so `AT-KEY` answered a "does not support associative
# indexing" Failure, and Dan's `DataFrame.series`/`.dtypes` read Nil (#21478).

plan 6;

class DS does Positional {
    has @.data;
    method elems { @!data.elems }
    method AT-POS($p) { @!data[$p] }
}

my $d = DS.new(data => [1, 2, 3]);
my $p = 0;
my $q = 2;
is $d[($p,)].List, (1,), 'a one-element list holding a variable';
is $d[($p, $q)].List, (1, 3), 'a list of variables';
is $d[$p, 1].List, (1, 2), 'a bare comma list mixing a variable and a literal';

sub slice(@s) { $d[@s] }
is slice(($q,)).List, (3,), 'a parameter bound to a list holding a variable';

sub rows(@objs, @s) { gather { @objs.map({ take DS.new(data => $_[@s]) }) } }
my @objs = DS.new(data => [1.5, 2]), DS.new(data => [3.5, 4]);
is rows(@objs, ($p,)).map(*.data[0]).List, (1.5, 3.5),
    'the slice built lazily inside gather/map reads each object';
is rows(@objs, ($p,)).map(*.data.are.^name).List, <Rat Rat>, 'and the values keep their type';

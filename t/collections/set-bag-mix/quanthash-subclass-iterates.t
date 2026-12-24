use Test;

# An instance of a Set, Bag or Mix subclass iterates as its pairs and prints
# under its own name (#23644).

plan 19;

class B is Bag { }
class S is Set { }
class M is Mix { }

is-deeply (gather { .take for B.new('x') }).List, (:x(1),), 'a Bag subclass in `for`';
is-deeply (gather { .take for S.new('x') }).List, (:x,), 'a Set subclass';
is-deeply (gather { .take for M.new('x') }).List, (:x(1),), 'a Mix subclass';
is-deeply (do for B.new('x') { .key }).List, ('x',), 'as a list of its keys';
my $b = B.new('x');
is (gather { .take for $b }).elems, 1, 'in a scalar it is one item';
isa-ok (gather { .take for $b })[0], B, '... itself';
my @a = B.new('x');
is-deeply @a, [:x(1),], 'assigned to an array';
is-deeply (|S.new('x'),), (:x,), 'slipped';

is-deeply run($*EXECUTABLE, '-e', 'class B is Bag { }; my $b = B.new("x"); .say for $b; $b.say; $b.put', :out).out.slurp,
    "B(x)\nB(x)\nx\n", '`say` prints its own gist';

class Listed is Bag { method list { (1, 2) } }
is-deeply (|Listed.new('x'),), (1, 2), 'its own `list` is slipped';
is-deeply (gather { .take for Listed.new('x') }).List, (:x(1),), 'but not iterated';

class Paired is Bag { method pairs { (a => 9,) } }
is-deeply (|Paired.new('x'),), (:a(9),), 'its own `pairs` are slipped';

class Iterated is Bag { method iterator { (3, 4).iterator } }
is-deeply (gather { .take for Iterated.new('x') }).List, (3, 4), 'its own `iterator` iterates';

sub flat(*@a) { @a.elems }
is flat(B.new('x')), 1, 'a slurpy keeps it whole or lists its one pair';

isa-ok B.new('x').Bag, B, '`.Bag` of a Bag subclass is the object itself';
class BH is BagHash { }
is BH.new('x').Bag.^name, 'Bag', 'another type is not';

my @whole = $b;
isa-ok @whole[0], B, 'a scalar holding one is stored whole';
isa-ok [B.new('x')][0], B, 'in square brackets it is one element';
my ($first) = B.new('x');
isa-ok $first, B, 'and in a list assignment';

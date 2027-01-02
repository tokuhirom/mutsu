use Test;

# One method of a role, called in turn on several classes that compose it: the
# types of its signature are those of the class of each call.

plan 9;

role Node {
    method itself(--> ::?CLASS) { self }
    method other($x --> ::?CLASS) { $x }
    method join-with(::?CLASS:D $x) { self.^name ~ $x.^name }
    method size(--> Int) { 3 }
    method whole(Int $n --> Int:D) { $n }
}
class Leaf does Node { }
class Tree does Node { }
class Twig is Leaf { }

my ($leaf, $tree) = Leaf.new, Tree.new;
my $twig = Twig.new;

is (^4).map({ $leaf.itself.^name ~ $tree.itself.^name }).unique.List, ('LeafTree',), 'the class as return type';
is (^4).map({ $leaf.join-with($leaf) ~ $tree.join-with($tree) }).unique.List,
    ('LeafLeafTreeTree',), 'the class as parameter type';
is (^4).map({ $leaf.size + $tree.size + $twig.whole(2) + $tree.whole(1) }).unique.List, (9,),
    'types that are the same for both';

for ^3 {
    try $leaf.other($tree);
    last unless $!;
    try $tree.other($leaf);
    last unless $!;
    LAST { ok $!, 'a value of the other class is refused as return value' }
}
for ^3 {
    try $leaf.join-with($tree);
    last unless $!;
    try $tree.join-with($leaf);
    last unless $!;
    LAST { ok $!, 'and as argument' }
}
is $leaf.other($twig).^name, 'Twig', 'a subclass is taken';
is $twig.join-with($leaf), 'TwigLeaf', 'by a parameter too';

# More classes than one would remember.
my @classes = (^12).map: { EVAL "class Many$_ does Node \{ \}; Many$_" };
my @answers = (^3).map: { @classes.map({ .new.itself.^name }).join(' ') };
is @answers.unique.elems, 1, 'many classes in turn';
is @answers[0], (^12).map({ "Many$_" }).join(' '), 'each of them its own';

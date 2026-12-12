use Test;

# An `is raw` multi called through its code object (`&f(...)`, a `my &g`
# alias, or a routine imported from a module) reads its sigilless parameter
# as the argument everywhere in its body; only its return keeps the
# container (#21250).

plan 9;

multi sizes(\x) is raw { x.elems }
is &sizes((1, 2, 3)), 3, 'a method call on the sigilless parameter sees the argument';
my &g = &sizes;
is g([4, 5]), 2, 'through a my &g alias';

multi keyed(\SELF) is raw { SELF.keys.sort.List }
my %h = a => 1, b => 2;
is-deeply &keyed(%h), <a b>, 'a hash argument keeps its keys';

multi pick(\SELF) is raw { SELF.AT-KEY('b') }
is &pick(%h), 2, 'AT-KEY on the sigilless parameter';

multi tail(\x) is raw { x }
my $a = 1;
my $r := &tail($a);
$r = 7;
is $a, 7, 'the return still hands back the caller container';

multi first-of(@a) is raw { @a[0] }
my @x = 1, 2;
my $q := &first-of(@x);
$q = 5;
is-deeply @x, [5, 2], 'an element returned raw is still the element container';

multi rwk($x is rw) is rw { $x }
my $b = 1;
my $s := &rwk($b);
$s = 4;
is $b, 4, 'an is rw multi called through its code object returns the container';

multi blk(\x) is raw { if True { x } }
my $c = 1;
my $t := &blk($c);
$t = 8;
is $c, 8, 'a raw tail inside a block keeps the container';

multi gist-of(\x) is raw { x.raku }
is &gist-of((1, 2)), '(1, 2)', '.raku of the sigilless parameter';

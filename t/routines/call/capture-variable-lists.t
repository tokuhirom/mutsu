use Test;

# `$0` is `$/[0]`. When its group is repeated that is a list, and no scalar
# container makes it one item.
plan 16;

"aab" ~~ / (a)+ (b) /;

my $n = 0;
$n++ for $0;
is $n, 2, 'for $0, as a modifier';
$n = 0;
for $0 { $n++ }
is $n, 2, 'for $0 { }';
$n = 0;
for ($0) -> $m { $n += $m.from }
is $n, 1, 'with a parameter gives each Match';
for $0 -> $x, $y { is "$x$y", 'aa', 'two at a time' }
$n = 0;
for $1 { $n++ }
is $n, 0, 'one Match gives its own captures, here none';
$n = 0;
for $0, $1 { $n++ }
is $n, 2, 'for $0, $1 gives each capture';
sub count { 'aab' ~~ / (a)+ /; my $c = 0; for $0 { $c++ }; $c }
is count(), 2, 'in a sub';
is (do for $0 { 1 }).elems, 2, 'do for';

my @a = $0;
is @a.elems, 2, 'an array assigned from it has its elements';
my ($p, $q) = $0;
is ~$q, 'a', 'and so has a list assignment';
is (flat $0, 1).elems, 3, 'flat flattens it';
is ($0, 1).flat.elems, 3, 'and so does .flat';
is ($0, 1).elems, 2, 'a list holds it as one element';

my $item = $0;
$n = 0;
for $item { $n++ }
is $n, 1, 'a scalar assigned from it is one item';
my $bound := $0;
$n = 0;
for $bound { $n++ }
is $n, 2, 'a name bound to it is not';

"a" ~~ / a [<ident> <!>]* /;
is $/.hash.keys.sort.join(' '), 'ident', '<!> leaves no capture name';

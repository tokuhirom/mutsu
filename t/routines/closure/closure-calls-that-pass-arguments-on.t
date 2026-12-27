use Test;

# Blocks that hand their arguments on: `-> |c { f(|c) }`, `-> *@a { f(|@a) }`.

plan 26;

sub show(|c) { c.raku }
sub first-of($a, $b = 'none') { "$a/$b" }
sub named-too($a, :$k = 0) { "$a:$k" }
sub sets($x is rw) { $x = $x + 1; $x + 0 }
sub count(*@a, *%h) { @a.elems ~ '|' ~ %h.elems }
sub dies-here(|) { die 'inside' }
sub gives-list { 1, 2 }

my &all = -> |c { show(|c) };
is all(1, 2), '\(1, 2)', 'positionals';
is all(), '\()', 'no arguments';
is all(1, :k(2)), show(1, :k(2)), 'a named argument';
is all([1, 2]), '\([1, 2])', 'an array stays one argument';
is all(Nil).chars > 0, True, 'Nil';
my @a = 1, 2;
is all(|@a), '\(1, 2)', 'a slip';
is all(@a), '\([1, 2])', 'an array variable';
is all('a' => 1), show('a' => 1), 'a quoted pair stays positional';

my &pos = -> |c { first-of(|c) };
is pos(1), '1/none', 'the callee fills in a default';
is pos(1, 2), '1/2', 'two of them';
dies-ok { pos() }, 'too few for the callee';
dies-ok { pos(1, 2, 3) }, 'too many for the callee';

my &adds = -> |c { named-too(|c, k => 5) };
is adds(3), '3:5', 'with a named argument of its own';
my &head = -> $x, |c { $x ~ first-of(|c) };
is head('x', 1, 2), 'x1/2', 'after another parameter';

my &wr = -> |c { sets(|c) };
my $v = 1;
is wr($v), 2, 'an is rw parameter behind it';
is $v, 2, '... writes the variable';
sub in-a-sub { my $w = 5; wr($w); wr($w); $w }
is in-a-sub() ~ in-a-sub(), '77', '... of a sub';
dies-ok { wr(1) }, '... and refuses a value';

my &arr = -> *@r { first-of(|@r) };
is arr(1, 2), '1/2', 'a slurpy';
my &flat = -> *@r { count(|@r) };
is flat(1, (2, 3)), '3|0', 'a slurpy flattens';
my &plus = -> +@r { count(|@r) };
is plus(@a), '2|0', 'a one-argument slurpy';
my &const = -> $x { named-too($x, k => 2) };
is const(4), '4:2', 'a constant named argument';

my &again = -> |c { all(|c) };
is again(1, 2), '\(1, 2)', 'through two blocks';
is (1, 2, 3).map(-> |c { first-of(|c) }).join(','), '1/none,2/none,3/none', '.map';

my &boom = -> |c { dies-here(|c) };
throws-like { boom(1) }, X::AdHoc, message => 'inside', 'an error inside';
my &list = -> |c { gives-list(|c) };
is list().elems, 2, 'a list';

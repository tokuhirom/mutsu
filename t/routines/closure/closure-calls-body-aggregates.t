use Test;

plan 29;

# A closure whose body declares an array or a hash, called through a variable.

my &arr = -> $a { my @b = $a, 2; @b.push(3); @b.elems };
is arr(1), 3, 'an array the body fills';
is arr(1), 3, '... afresh on every call';

my &vals = -> $a { my @b = $a, 2; @b[0] = 9; @b[1]++; @b.join(',') };
is vals(1), '9,3', 'element stores';

my &hash = -> $a { my %h; %h<x> = $a; %h<y>++; %h<x> + %h<y> };
is hash(4), 5, 'a hash the body fills';
is hash(4), 5, '... afresh on every call';

my &copy = -> @a { my @b = @a; @b[0] = 5; @b };
my @src = 1, 2;
is copy(@src).join(','), '5,2', 'a copy of a parameter';
is @src.join(','), '1,2', '... which stays';

my &give = -> $a { my @b = $a,; @b };
my @one := give(1);
my @two := give(2);
@one.push(7);
is @one.join(','), '1,7', 'the body hands out its array';
is @two.join(','), '2', '... a new one each time';

my &give-hash = -> $k { my %h; %h{$k} = 1; %h };
my %one := give-hash('a');
my %two := give-hash('b');
%one<c> = 2;
is %one.keys.sort.join(','), 'a,c', 'the body hands out its hash';
is %two.keys.sort.join(','), 'b', '... a new one each time';

my &empty = -> $a { my @b; @b.elems + $a };
is empty(1), 1, 'an array without a value';
is empty(2), 2, '... again';

my &loop = -> $m { my @r; for ^$m -> $i { @r.push($i * 2) }; @r.sum };
is loop(4), 12, 'pushes from a loop';

my &per-item = -> $m { my @all; for ^$m -> $i { my @x = $i, $i; @x.push(1); @all.push(@x.elems) }; @all.join(',') };
is per-item(3), '3,3,3', 'an array declared in a loop body';

my &gather-refs = -> $m { my @all; for ^$m -> $i { my @x = $i,; @all.push(@x) }; @all };
is gather-refs(3).map(*.[0]).join(','), '0,1,2', '... is a new one for each item';

my &count = -> @w { my %c; for @w -> $w { %c{$w}++ }; %c.sort.map({ .key ~ .value }).join(',') };
is count(<a b a>), 'a2,b1', 'a tally';

my @b = 'outer';
my &same = -> $a { my @b = $a,; @b.push(2); @b.elems };
is same(1), 2, 'the caller has a variable of that name';
is @b.join(','), 'outer', '... which stays';
sub in-routine { my @b = 'r'; my %h = z => 1; same(1); hash(1); @b[0] ~ %h.keys }
is in-routine(), 'rz', '... in a routine too';

my &rec = -> $d { my @l = $d,; @l.push(rec($d - 1)) if $d > 0; @l.elems };
is rec(4), 2, 'a recursive call has its own';

my &cond = -> $a { if $a { my @x = 1, 2; @x.push(3); return-value(@x) } else { 0 } };
sub return-value(@v) { @v.sum }
is cond(1), 6, 'an array in a branch';
is cond(0), 0, '... not taken';

my &wrong = -> $a { my @b = 1; @b.nope };
throws-like { wrong(1) }, X::Method::NotFound, 'an error with an array alive';
is arr(1), 3, '... and later calls work';

my &size = -> $a { my @b; @b[3] = $a; @b.elems };
is size(1), 4, 'a store past the end';
my &slurp = -> $a { my @b = ^$a; @b.elems };
is slurp(5), 5, 'a range is stored as elements';

my @shared = <s h>;
my &per-thread = -> $t { my @b = $t,; my %h; for ^20 -> $i { @b.push($i); %h{$i} = $t }; @b.elems ~ '/' ~ %h.values.sum };
is (^4).map(-> $t { start { (^10).map({ per-thread($t) }).unique.join } })>>.result.join(' '),
    '21/0 21/20 21/40 21/60', 'from several threads';
is @shared.join, 'sh', '... while the program has arrays of its own';

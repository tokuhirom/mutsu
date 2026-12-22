# A required plain `:@x!` / `:%x!` of a sub binds the caller's container on the
# light call path. Every site is called repeatedly, with values that path takes
# and values it must leave to the general binder.
use Test;

plan 28;

sub total(:@xs!, :$scale = 1) { @xs.sum * $scale }
my @a = 1, 2, 3;
is (^4).map({ total(xs => @a) }).tail, 6, 'an array';
is (^4).map({ total(xs => @a, scale => $_) }).join(','), '0,6,12,18', 'beside a scalar named';
is (^4).map({ total(xs => (4, 5)) }).tail, 9, 'a List';
is (^4).map({ total(xs => (1..4)) }).tail, 10, 'a Range';
is (^4).map({ total(xs => @a.map(* + 1)) }).tail, 9, 'a Seq';
my $item = [7, 8];
is (^4).map({ total(xs => $item) }).tail, 15, 'an itemized array in a scalar';

# The container is the caller's.
sub add($v, :@into!) { @into.push($v); @into.elems }
{
    my @l;
    add($_, into => @l) for ^5;
    is @l.join(','), '0,1,2,3,4', 'push reaches the caller';
    sub reset-it(:@into!) { @into = 9, 9 }
    reset-it(into => @l) for ^3;
    is @l.join(','), '9,9', 'a whole assignment reaches the caller';
}
sub mixed(@into, :$last) { @into = 1, $last }
sub mixedh(%into, :$last) { %into = z => $last }
{
    my @l;
    mixed(@l, last => $_) for ^3;
    is @l.join(','), '1,2', 'a whole assignment to a positional @x beside a named parameter';
    my %h = a => 1;
    mixedh(%h, last => $_) for ^3;
    is %h.pairs.map({ .key ~ .value }).join, 'z2', 'and to a positional %x';
}
sub put($k, :%into!) { %into{$k} = $k; %into.elems }
{
    my %h;
    put($_, into => %h) for <a b c>;
    is %h.keys.sort.join, 'abc', 'a hash store reaches the caller';
    is (^3).map({ put('z', into => { a => 1 }) }).tail, 2, 'a hash literal';
}

# A typed container brings its element type along.
{
    my Int @t = 1, 2;
    add(3, into => @t) for ^3;
    is @t.elems, 5, 'a typed array is shared';
    my $died = 0;
    for ^3 { add('s', into => @t); CATCH { default { $died++ } } }
    is $died, 3, 'and still refuses a wrong element';
}

# Wrong and missing values.
for ^2 { dies-ok { total(xs => 5) }, "an Int is not Positional ($_)" }
for ^2 { dies-ok { total(scale => 2) }, "omitting :\@xs dies ($_)" }
throws-like { total(scale => 2) }, Exception, message => /xs/, 'the error names it';
for ^2 { dies-ok { put('a', into => 5) }, "an Int is not Associative ($_)" }

# The parameter is a fresh name each call: a closure keeps its own.
sub keep(:@xs!) { -> { @xs.join('-') } }
{
    my @c = (^3).map: { keep(xs => [$_, $_ + 1]) };
    is @c.map({ $_() }).join(' '), '0-1 1-2 2-3', 'closures keep their own arrays';
}

# Last one wins, and recursion keeps frames apart.
is (^3).map({ total(xs => @a, xs => [10]) }).tail, 10, 'the last of two same-named arguments';
sub walk(:@xs!) { @xs ?? @xs[0] + walk(xs => @xs[1..*]) !! 0 }
is (^3).map({ walk(xs => [1, 2, 3, 4]) }).tail, 10, 'recursion';

# A multi with the same shape.
multi choose(Int $x, :@k!) { "int {@k.elems}" }
multi choose(Str $x, :@k!) { "str {@k.elems}" }
{
    my @got;
    for ^4 { @got.push: choose(1, k => @a); @got.push: choose('s', k => (1, 2)) }
    is @got.tail(2).join('|'), 'int 3|str 2', 'a multi winner';
    is (^3).map({ choose(1, k => 1..5) }).tail, 'int 5', 'a multi winner given a Range';
    dies-ok { choose(1, k => 5) }, 'a multi given a non-Positional';
}
is @a.join(','), '1,2,3', 'the source array is unchanged';

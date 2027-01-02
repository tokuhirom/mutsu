use Test;
# A compiled body calls a sub whose named parameters are all left out.
plan 21;

sub every(&f, $n = 2500) { my $r; $r = f() for ^$n; $r }
my $calls = 0;
sub f($x, :$k) { $calls++; $k.defined ?? "$x/$k" !! "$x-" }
sub via-f($x) { 'v' ~ f($x) }
is every({ via-f(1) }), 'v1-', 'an optional one is undefined';
is $calls, 2500, 'each call ran once';
sub given-f($x) { do given $x { when Int { f($x) }; default { f($x, k => 2) } } }
is every({ given-f(1) ~ given-f('a') }), '1-a/2', 'in a clause, beside a call that passes it';

sub typed($x, Int :$k, Str :$s) { ($k, $s, $x).raku }
sub via-typed($x) { typed($x) ~ '' }
is every({ via-typed(1) }), (Int, Str, 1).raku, 'typed ones';
sub constant-default($x, :$k = 3, :$s = 'q') { "$x$k$s" }
sub via-constant($x) { constant-default($x) ~ '' }
is every({ via-constant(1) }), '13q', 'constant defaults';
my $outer = 0;
sub computed-default($x, :$k = $x * 2, :$n = $outer++) { "$x$k" }
sub via-computed($x) { computed-default($x) ~ '' }
is every({ via-computed(4) }), '48', 'a default computed from another parameter';
is $outer, 2500, 'and one with an effect, once for each call';
sub listed($x, :@l, :%h) { @l.elems + %h.elems + $x }
sub via-listed($x) { 1 + listed($x) }
is every({ via-listed(4) }), 5, 'an array and a hash';
sub listed-apart($x, :@l) { @l.push($x); @l.elems }
sub via-apart($x) { 0 + listed-apart($x) }
is every({ via-apart(4) }), 1, 'a new array for each call';

sub required($x, :$k!) { $x }
sub via-required($x) { 1 + required($x) }
throws-like { via-required(1) }, Exception, 'a required one is missing', message => /k/;
is every({ (try via-required(1)) // 'none' }, 2000), 'none', 'every time';
sub wide($x, $y = 5, :$k) { $x + $y }
sub via-wide($x) { 1 + wide($x) }
is every({ via-wide(1) }), 7, 'beside an optional positional one';
sub two($x, $y, :$k) { $x }
sub via-few($x) { 1 + two($x) }
is every({ (try EVAL(q[via-few(1)])) // 'none' }, 300), 'none', 'too few positional ones';
sub rw($x is rw, :$k) { $x++; 1 }
sub via-rw($y) { my $x = $y; my $r = rw($x); "$r$x" }
is every({ via-rw(4) }), '15', 'the variable of the caller';
sub copies($x is copy, :$k) { $x++; $x }
sub via-copies($y) { my $x = $y; my $r = copies($x); "$r$x" }
is every({ via-copies(4) }), '54', 'a copy';
sub slurps($x, :$k, *%o) { %o.elems + $x }
sub via-slurps($x) { 1 + slurps($x) }
is every({ via-slurps(4) }), 5, 'a slurpy hash';
sub array-arg(@a, :$k) { @a[0]++; @a.elems }
sub via-array { my @a = 1, 2; my $n = array-arg(@a); "$n@a[]" }
is every({ via-array() }), '22 2', 'an array argument is the array';
multi m(Int $x, :$k) { 'i' }
multi m(Str $x, :$k) { 's' }
sub via-multi($x) { 'm' ~ m($x) }
is every({ via-multi(1) ~ via-multi('a') }), 'mims', 'a multi';
sub aliased($x, :key(:$k)) { $k // $x }
sub via-aliased($x) { 1 + aliased($x) }
is every({ via-aliased(4) }), 5, 'one with two names';
sub junction($x, :$k) { $x ~~ Int ?? 'one' !! 'other' }
sub via-junction($x) { 'j' ~ junction($x) }
is every({ via-junction(3) }), 'jone', 'before a junction';
ok via-junction(any(3, 'a')) eq 'jother', 'a junction is threaded';

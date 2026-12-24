use Test;

# A modifying store into an element of a container declared in place (#23702).

plan 19;

sub or-store($v) { (state @t)[0] //= $v; @t[0] }
or-store(3);
is or-store(4), 3, 'a state array keeps its element for //=';

sub or-value($v) { (state @t)[0] //= $v }
is-deeply (3, 4, 5).map({ or-value($_) }).List, (3, 3, 3), 'the value of //=';

sub hash-or($v) { (state %t){1} //= $v }
is-deeply (3, 4).map({ hash-or($_) }).List, (3, 3), 'a state hash';

sub scalar-root($v) { (state $h){$v} //= 7; $h.keys.sort.join(' ') }
scalar-root(1);
is scalar-root(2), '1 2', 'a state scalar holding a hash';

sub nested($v) { (state @t)[0]<a> ||= $v; @t[0]<a> }
nested(1);
is nested(2), 1, 'an element of an element';

sub initialized($v) { (state @t = 5)[1] //= $v; @t.join(' ') }
initialized(1);
is initialized(2), '5 1', 'a state array with an initializer';

sub add($v) { (state @t)[0] += $v; @t[0] }
add(1);
is add(2), 3, '+=';

sub custom($v) { (state @t)[0] [+]= $v; @t[0] }
custom(1);
is custom(2), 3, '[+]=';

sub count($v) { (state %seen){$v}++; %seen{$v} }
count('a');
is count('a'), 2, 'postfix ++ on a state hash';

sub first-time($v) { !(state %seen){$v}++ }
is-deeply <a b a c b>.grep(&first-time).List, <a b c>, 'the "seen" idiom';

sub pre() { ++(state @t)[0] }
pre();
is pre(), 2, 'prefix ++';

sub down() { (state @t)[0]--; @t[0] }
down();
is down(), -2, 'postfix --';

sub multi-dim($v) { (state @t)[0;1] //= $v; @t[0][1] }
multi-dim(1);
is multi-dim(2), 1, 'a multi-dimensional subscript';

my $runs = 0;
sub start() { $runs++; (1, 2) }
(my @once = start())[0] += 5;
is-deeply @once, [6, 2], 'a my array with an initializer';
is $runs, 1, 'its initializer runs once';

(my %fresh)<a> += 2;
is-deeply %fresh, %(a => 2), 'a my hash is visible afterwards';

is (for 1..2 { (my @t)[0] += $_; @t[0] }).join(' '), '1 2', 'a my array is fresh each time';

# A contextualizer opens no block either: its `state` belongs to the routine.
sub in-item { $( state $n = 0; $n++ ) }
is (in-item, in-item).join(','), '0,1', 'state in $( ... )';
sub in-block { do { state $n = 0; $n++ } }
is (in-block, in-block).join(','), '0,0', 'state in do { ... }';

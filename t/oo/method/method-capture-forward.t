use Test;

# A trailing `|c` in a method, called repeatedly so that the site's plan is
# used. The Capture holds the caller's containers.

plan 33;

class P {
    method m($x, $y = 'd', :$k = 'n') { "$x $y $k" }
    method none { 'none' }
    method inc($x is rw) { $x++; 'inc' }
    method kinc(:$k! is rw) { $k++; 'kinc' }
    method many(*@a, *%h) { @a.elems ~ '/' ~ %h.keys.sort.join(',') }
    multi method mm(Int $x) { 'int' }
    multi method mm(Str $x) { 'str' }
}

class F is P {
    has $.log = 0;
    method cap(|c) { c }
    method fwd(|c) { self.m(|c) }
    method fwd-none(|c) { self.none(|c) }
    method fwd-inc(|c) { self.inc(|c) }
    method fwd-kinc(|c) { self.kinc(|c) }
    method fwd-many(|c) { self.many(|c) }
    method fwd-mm(|c) { self.mm(|c) }
    method lead($first, |c) { "$first:{ c.elems }:{ c.list.join(',') }:{ c.hash.keys.sort.join(',') }" }
    method opt($first?, |c) { ($first // 'none') ~ ':' ~ c.list.join(',') }
    method assign(|c) { c[0] = 9 }
    method count(|c) { $!log += c.elems; self }
    method block(|c) { (1, 2).map({ $_ + c[0] }).join(',') }
    method closure(|c) { -> { c[0] } }
    method local(|c) { my $s = 0; $s += $_ for c.list; $s }
    method m2(|c) { self.fwd(|c) }
    method again(|c) { my $r = c[0] > 0 ?? self.again(c[0] - 1) !! 'end'; "{ c[0] }$r" }
    method write-c(|c) { c = 5 }
}

my $o = F.new;
sub thrice(&f) { (f() for ^3).unique.join('|') }

is-deeply $o.cap(1, 2, :a), \(1, 2, :a), 'the Capture';
is-deeply $o.cap, \(), 'an empty one';
is thrice({ $o.fwd(1) }), '1 d n', 'one positional';
is thrice({ $o.fwd(1, 2) }), '1 2 n', 'two';
is thrice({ $o.fwd(1, :k<v>) }), '1 d v', 'a named argument';
is thrice({ $o.fwd(:k<v>, 1, 2) }), '1 2 v', 'a named argument first';
is thrice({ $o.fwd-none }), 'none', 'no arguments';
is thrice({ $o.fwd-many(1, 2, 3, :b, :a) }), '3/a,b', 'into slurpies';
is thrice({ $o.fwd-mm(1) }), 'int', 'a multi, Int';
is thrice({ $o.fwd-mm('s') }), 'str', 'a multi, Str';
is thrice({ $o.lead('f', 1, 2, :z) }), 'f:2:1,2:z', 'after a positional parameter';
is thrice({ $o.lead('f') }), 'f:0::', 'nothing left';
is thrice({ $o.lead(:z, 'f', 1) }), 'f:1:1:z', 'a named argument before the positional one';
is thrice({ $o.opt }), 'none:', 'after an optional parameter, omitted';
is thrice({ $o.opt(1, 2, 3) }), '1:2,3', 'after an optional parameter, given';

my $n = 0;
$o.fwd-inc($n) for ^3;
is $n, 3, 'an `is rw` parameter behind the forward writes the variable';
my $k = 0;
$o.fwd-kinc(:$k) for ^3;
is $k, 3, 'and a named one';
my $v = 1;
$o.assign($v);
is $v, 9, 'an assignment to an element';
my @a = 1, 2;
$o.fwd-inc(@a[1]) for ^2;
is @a[1], 4, 'an array element';
dies-ok { $o.assign(1) }, 'a literal is not writable';
dies-ok { $o.write-c(1) }, 'nor is the parameter';

$o.count(1, 2).count(3) for ^2;
is $o.log, 6, 'an attribute is written';
is thrice({ $o.block(10) }), '11,12', 'read in a block';
my @c = (1..3).map({ $o.closure($_) });
is @c.map({ $_() }).join(','), '1,2,3', 'each closure keeps its own';
is thrice({ $o.local(1, 2, 3) }), '6', 'beside a `my`';
is thrice({ $o.m2(4, :k<q>) }), '4 d q', 'forwarded twice';
is $o.again(2), '210end', 'recursion';

my \c = 'outer';
$o.fwd(1);
is c, 'outer', 'the caller\'s own `c`';
sub f { my $c = 5; $o.cap(1); $c = 6; $c }
is f(), 6, 'and `$c` stays writable';

class G is F { method fwd(|c) { 'G' ~ callsame } }
is thrice({ G.new.fwd(1, 2) }), 'G1 2 n', 'with a redispatch';
class H is F { method fwd(|c) { 'H' ~ nextwith(7) } }
is thrice({ H.new.fwd(1, 2) }), '7 d n', 'nextwith leaves the method';
is thrice({ F.fwd(3) }), '3 d n', 'on the type object';
class N { has $.a; method new(|c) { self.bless(|c) } }
is thrice({ N.new(:a(4)).a }), '4', 'in a constructor';

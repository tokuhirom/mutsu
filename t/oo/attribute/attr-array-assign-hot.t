# `@!a = e` in a method that is called often enough to run its compiled body,
# next to the shapes that body must leave to the ordinary store.
use Test;

plan 35;

class V {
    has @.a; has @.b; has Int @.i; has @.d is default(7); has $.n is rw = 0;
    method copy(V:D $f, Bool:D :deep(:deep-copy(:$clone)) = False) {
        @!a = $clone ?? $f.a.clone !! $f.a;
        @!b = $clone ?? $f.b>>.clone.Array !! $f.b;
        $!n = $f.n;
        return self
    }
    method set(\v)       { @!a = v; @!a }
    method set-arr(@v)   { @!a = @v; @!a }
    method set-item($v)  { @!a = $v; @!a }
    method set-list($v)  { @!a = @$v; 1 }
    method count($v)     { $!n = $!n + 1; @!a = $v.map({ $_ * 2 }); $!n = $!n + 1; @!a.elems }
    method xx($n)        { @!a = 0 xx $n; @!a.elems }
    method typed(@v)     { @!i = @v; @!i.elems }
    method def(@v)       { @!d = @v; @!d[9] }
    method self-set      { @!a = @!a; @!a.elems }
    method swap          { @!a = @!a.reverse; @!a[0] }
    method expr($v)      { my $r = (@!a = @$v); $r.elems }
    method cond($v, $c)  { if $c { @!a = @$v } else { @!a = () }; @!a.elems }
    method twice($v)     { $!n = 5; @!a = @$v; @!b = @$v; $!n = 6; @!a.elems + @!b.elems }
}
my $src = V.new(a => (1, 2), b => (3, [4, 5]), n => 9);
my $v;
$v = V.new.copy($src, :clone) for ^400;
is-deeply $v.a, [1, 2], 'a copied array';
is-deeply $v.b, [3, [4, 5]], 'elements cloned one by one';
is $v.n, 9, 'a scalar store after them';
$v.a.push(3);
is $src.a.elems, 2, 'the copy is its own array';
$v = V.new.copy($src) for ^400;
$v.a.push(3);
is $src.a.elems, 2, 'and so is one that was not cloned';

my $held = $v.a;
$v.set((7, 8, $_)) for ^400;
is-deeply $held, [7, 8, 399], 'a holder of the array sees the store';
$v.set-arr([7, $_]) for ^400;
is-deeply $held, [7, 399], 'from an array parameter';
$v.set-item((1, 2)) for ^400;
is-deeply $held, [(1, 2),], 'a list in a scalar is one element';
is $v.set(5).elems, 1, 'a single value';
is-deeply $v.set($(1, 2)).elems, 1, 'an itemized list is one element';
is $v.set-list([1, 2, 3]), 1, 'a statement';
is $v.a.elems, 3, 'stores the elements';
is-deeply $v.set((1, Nil, 3))[1], Any, 'a Nil element is the default';
my $x = 1;
my @arr := V.new.set(($x, 2));
$x = 9;
is @arr[0], 1, 'elements are copies of variables';

my $c = V.new;
my $calls = 0;
is $c.count((1, 2, 3)), 3, 'a Seq' for ^1;
$c.count((1, 2)) for ^400;
is-deeply $c.a, [2, 4], 'the elements of a Seq';
is $c.n, 802, 'the stores around it run once';
my $boom = V.new;
$boom.set((1, 2));
sub bad($o) { $o.count((1, 2, 3).map({ die 'no' if $_ == 2; $_ })) }
throws-like { bad($boom) }, X::AdHoc, message => 'no', 'an error while the Seq is read';
is $boom.n, 1, 'after the store before it, and no later one';
is-deeply $boom.a, [1, 2], 'leaves the array';

is $c.xx(3), 3, 'xx' for ^1;
$c.xx(4) for ^400;
is-deeply $c.a, [0, 0, 0, 0], 'repeated elements';
$c.typed([1, 2]) for ^400;
is-deeply $c.i.List, (1, 2), 'a typed array';
throws-like { $c.typed(['x']) }, X::TypeCheck::Assignment, 'refuses another type';
is $c.i.elems, 2, 'and keeps its elements';
my $dv; $dv = $c.def([1]) for ^400;
is $dv, 7, 'a default stays';
$c.set((1, 2, 3)); $c.self-set for ^400;
is $c.a.elems, 3, 'an array assigned to itself';
$c.swap for ^401;
is-deeply $c.a, [3, 2, 1], 'reversed in place';
my $e; $e = $c.expr((4, 5)) for ^400;
is $e, 2, 'an assignment used as a value';
$e = $c.cond((1, 2), $_ %% 2) for ^401;
is $e, 2, 'in a branch';
is $c.cond((1, 2), False), 0, 'and the other one';
is $c.twice((1, 2, 3)), 6, 'two in one body' for ^1;
$c.twice((1, 2, 3)) for ^400;
is $c.n, 6, 'with stores before and after';

role R { has @!r; method fill($v) { @!r = @$v; @!r.elems } }
class D does R { }
my $d = D.new; my $r; $r = $d.fill((1, 2)) for ^400;
is $r, 2, "a role's attribute";
class Sub is V { method re(@v) { self.set-arr(@v); self.a.elems } }
my $s = Sub.new; $r = $s.re((1, 2, 3)) for ^400;
is $r, 3, "a parent's method";

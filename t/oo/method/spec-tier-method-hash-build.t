use Test;

# Methods that copy their named arguments into a hash and fill it in place,
# run often enough for the specializing tier (ADR-22739) to compile them.

plan 24;

class Moved {
    has @.f;
    has @.lo;
    has @.hi;
    method bounds() { %(min => @!lo, max => @!hi) }
    method go(:@point is copy, :$jac is copy, Bool:D :fb(:$full) = False, :$extra --> Map:D) {
        my %b = self.bounds;
        if $full || (%b.values.flat(:hammer).any ~~ Callable:D) {
            my %res = :@point, :$jac;
            %res<full> = True;
            return %res;
        } else {
            my %res = :@point, :$jac;
            for ^self.lo.elems -> $i {
                with self.f[$i] {
                    my %h = self.f[$i](@point[$i], %b<min>[$i], %b<max>[$i]);
                    %res<point>[$i] = %h<p>;
                    %res<jac> = %res<jac> * %h<j>;
                }
            }
            return %res;
        }
    }
}

my &scale = -> $x, $a, $b { %(p => $a + ($b - $a) * $x, j => $b - $a) };
my $m = Moved.new(f => [&scale, Any, &scale], lo => [0, 0, 1], hi => [2, 2, 5]);
my @p = 0.5, 0.25, 0.5;
my (%r, $sum);
for ^600 { %r = $m.go(point => @p, jac => 1e0); $sum += %r<jac> }
is $sum, 4800e0, 'every call multiplies the factors';
is %r<point>.join(' '), '1 0.25 3', 'the rows are stored into the copy';
is @p.join(' '), '0.5 0.25 0.5', 'the caller array is untouched';
is $m.go(point => @p, jac => 2).<jac>, 16, 'an Int argument after a Num one';
is $m.go(point => @p, jac => 1e0, fb => True).<full>, True, 'the outer name of an alias';
is $m.go(point => @p, jac => 1e0, full => True).<full>, True, 'the inner name of an alias';
nok $m.go(point => @p, jac => 1e0, fb => False)<full>:exists, 'the alias given as False';
is $m.go(point => @p, jac => 'x', full => True).<jac>, 'x', 'another argument type';
my $n = Moved.new(f => [&scale,], lo => [{ 0 },], hi => [1,]);
is $n.go(point => [0.5,], jac => 1).<full>, True, 'a code bound takes the other branch';
my $short = $m.go(point => [0.5,], jac => 1e0);
is $short<point>.elems, 3, 'a store past the end extends the copy';
is $short<point>[0], 1, 'and the one before it is kept';
throws-like { $m.go(point => @p, jac => 1e0, fb => 3) }, X::TypeCheck, 'the alias keeps its type';
my %x = $m.go(point => @p, jac => 1e0);
%x<point>[0] = 'mine';
is $m.go(point => @p, jac => 1e0)<point>[0], 1, 'each call makes its own array';

# The named array without `is copy` is the caller's.
class Shared {
    method go(:@row, :$v) { my %r = :@row, :$v; %r<row>[0] = $v; %r<v> = 1; %r }
}
my @row = 0, 7;
my %s;
for 1..600 -> $v { %s = Shared.new.go(:@row, :$v) }
is @row.join(' '), '600 7', 'a store reaches the array of the caller';
is %s<v>, 1, 'the hash entry is replaced';

# A block that reads the hash through a closure, after the compiled part.
class Closed {
    method go(:$k is copy) { my %h = :$k, b => 2; with %h<b> { %h<k> = %h<k> + 1 }; my @l = <k b>.map({ %h{$_} }); $k = 9; @l.join(',') ~ $k }
}
my $c;
for ^600 { $c = Closed.new.go(k => 4) }
is $c, '5,29', 'a closure sees the stores; the `is copy` scalar is writable';

# `with` on elements held as objects, code and undefined values.
class Conds { has @.e; method n { my $n = 0; for ^@!e.elems -> $i { with self.e[$i] { $n = $n + 1 } }; $n } }
my $count;
for ^600 { $count = Conds.new(e => [1, Any, 'a', { 1 }, Conds.new, [1], Int]).n }
is $count, 5, 'definedness of every kind of element';
class Failing { method go(:@a is copy) { my %h = :@a, n => 0; with @a[0] { %h<n> = @a.elems }; %h<n> } }
my $e;
for ^600 { $e = Failing.new.go(a => [1, 2, 3]) }
is $e, 3, '.elems of the copy';

# The same constructs in a scope with an import, and stores into the elements
# of the receiver's own `@` attribute.
{
    use Test;
    class Scoped {
        has @.d;
        has Int @.t;
        method go(:$k is copy, :$n) {
            my %h = :$k, p => 1;
            for ^@!d.elems -> $i { @!d[$i] = %h<p> + $i + $n }
            for ^@!t.elems -> $i { @!t[$i] = $i + $n }
            %h<k>
        }
        method put($i, $v) { my %h = i => $i, v => $v; @!d[$i] = $v; %h<v> }
        method put-typed($i, $v) { my %h = i => $i, v => $v; @!t[$i] = $v; %h<v> }
    }
    my $s = Scoped.new(d => [0, 0, 0], t => Array[Int].new(0, 0));
    my $held := $s.d[1];
    my $r;
    for ^600 -> $n { $r = $s.go(k => 5, :$n) }
    is "$r $s.d()", '5 600 601 602', 'attribute elements are stored in place';
    is $held, 601, 'an element bound elsewhere sees the store';
    is $s.t.join(' '), '599 600', 'elements of a typed attribute';
    for ^600 -> $n { $s.put($n %% 599 && $n ?? 4 !! 0, $n); $s.put-typed(0, $n) }
    is $s.d.elems, 5, 'a store past the end extends the attribute';
    throws-like { $s.put-typed(0, 'x') }, X::TypeCheck, 'a typed attribute keeps its type';
    is $s.t[0], 599, 'and its element';
}

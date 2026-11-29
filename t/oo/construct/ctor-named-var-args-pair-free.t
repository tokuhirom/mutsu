use Test;

# `Class.new(k => $var)` where `$var` is a plain lexical, the topic or a
# readonly parameter: the named value travels out-of-band, and the
# construction lane takes the variable's current value without a Pair. Every
# other callee still gets the variable's container.

plan 16;

class P { has $.x; has $.y; has @.l }

my @a;
for 1..3 -> $i { @a.push: P.new(x => $i, y => $i * 10) }
is @a.map({ .x ~ ":" ~ .y }).join(","), "1:10,2:20,3:30", 'a readonly loop parameter';

my @b;
for ^3 { @b.push: P.new(x => $_) }
is @b.map(*.x).join(","), "0,1,2", 'the topic';

my @c;
my $v = 0;
for ^3 { $v += 5; @c.push: P.new(x => $v) }
is @c.map(*.x).join(","), "5,10,15", 'a plain lexical';
$v = 99;
is @c[2].x, 15, 'the attribute holds a copy, not the variable';

my @d;
my $arr = [1, 2];
for ^3 { @d.push: P.new(x => $arr) }
is @d[2].x.elems, 2, 'an itemized Array value is one attribute value';
ok @d[2].x === $arr, 'the attribute holds the same Array';

my @e;
my @list = 1, 2, 3;
sub mk(@l) { P.new(l => @l) }
for ^3 { @e.push: P.new(l => @list) }
is @e[2].l.elems, 3, 'an @ attribute from an array variable';
@list.push(4);
is @e[2].l.elems, 3, 'the @ attribute is its own copy';

my @f;
my $later = 1;
for ^3 { @f.push: P.new(x => $later, y => ($later = 7)) }
is @f[0].x, 7, 'a later argument write shows through';

class W {
    method rw(:$x! is rw) { $x = "w" }
    method slurp(*%h) { %h<x> = "s" }
}
my $target = "t";
for ^3 { W.rw(x => $target) }
is $target, "w", 'an rw named parameter of a method still writes through';
$target = "t";
for ^3 { W.slurp(x => $target) }
is $target, "s", 'a named slurpy of a method still writes through';

class T {
    has $.x;
    submethod TWEAK(:$x is raw) { }
}
my @t;
for 1..3 -> $i { @t.push: T.new(x => $i) }
is @t.map(*.x).join(","), "1,2,3", 'a class with TWEAK takes the full path';

class Typed { has Int $.n }
my @err;
for ^3 { my $s = "nope"; @err.push: (try Typed.new(n => $s)) // $!.^name }
is @err[2], "X::TypeCheck::Assignment", 'a type check failure on a variable value';

my int $native = 5;
my @n;
for ^3 { @n.push: P.new(x => $native) }
is @n[2].x, 5, 'a native int variable';

sub inner($p) { P.new(x => $p, y => 2) }
is inner(41).x, 41, 'a readonly sub parameter';
is (^4).map({ inner($_).x }).sum, 6, 'the same site called repeatedly';

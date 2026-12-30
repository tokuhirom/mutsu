use Test;

# Methods whose body names a type parameter of their role, called many times:
# each call must see the parameter of its own composition.

plan 31;

role R[::T] {
    method t()        { T }
    method name()     { T.^name }
    method is($v)     { $v ~~ T }
    method arr()      { Array[T].new }
    method add($n)    { my $x = $n; $x = $x + 1; T.^name ~ $x }
    method block()    { (1, 2).map({ T.^name ~ $_ }).join(',') }
    method later()    { -> { T } }
    method deflt($n = 3) { T.^name ~ $n }
    method named(:$n) { T.^name ~ ($n // 'none') }
    method nested($n) { $n ?? self.nested($n - 1) !! T }
    method other($o)  { ($o.t, T) }
    method rest(*@a)  { T.^name ~ @a.elems }
    method typed(T $v) { $v }
    method ret($v --> T) { $v }
    method cond($v)   { $v ~~ T ?? "yes" !! "no" }
    method fresh()    { my T $x; $x }
}
class A does R[Int] { }
class B does R[Str] { }
class A2 is A { }

my $a = A.new;
my $b = B.new;

sub twice(&c) { (^20).map({ c() }).unique(:as(*.raku)).map(*.raku).join('|') }

is twice({ $a.t }), 'Int', 'the parameter as a value';
is twice({ $b.t }), 'Str', 'in another composition';
is (^10).map({ ($_ %% 2 ?? $a !! $b).name }).join(' '), ('Int Str' xx 5).join(' '),
    'one call site, two compositions';
is twice({ A2.new.name }), '"Int"', 'through a subclass';
is twice({ $a.is(1), $a.is('x'), $b.is('x') }), '(Bool::True, Bool::False, Bool::True)',
    'a smartmatch against it';
is twice({ $a.arr.of.^name ~ $b.arr.of.^name }), '"IntStr"', 'inside another type';
is twice({ $a.add(4) }), '"Int5"', 'beside a lexical of the body';
is twice({ $a.block }), '"Int1,Int2"', 'in a block of the body';
is twice({ ($a.later)().^name ~ ($b.later)().^name }), '"IntStr"', 'in a closure called later';
is twice({ $a.deflt ~ $b.deflt(5) }), '"Int3Str5"', 'with a default';
is twice({ $a.named ~ $b.named(:n(2)) }), '"IntnoneStr2"', 'with a named parameter';
is twice({ $a.nested(3).^name }), '"Int"', 'in a recursive method';
is twice({ $a.other($b).map(*.^name).join }), '"StrInt"', 'after calling the other composition';
is twice({ $b.rest(1, 2) }), '"Str2"', 'with a slurpy';
is twice({ $a.typed(3) }), '3', 'as a parameter type';
dies-ok { $a.typed('x') }, 'a parameter type refuses';
is twice({ $b.ret('q') }), '"q"', 'as a return type';
dies-ok { $b.ret(1) }, 'a return type refuses';
is twice({ $a.cond(1) ~ $b.cond(1) }), '"yesno"', 'in a condition';
is twice({ $a.fresh.^name ~ $b.fresh.^name }), '"IntStr"', 'as the type of a variable';
is twice({ A.name ~ B.name }), '"IntStr"', 'on the type object';

# The caller's own names stay as they are.
{
    my $T = 'mine';
    $a.name for ^5;
    is $T, 'mine', "the caller's variable";
    class T { method hi { 'hi' } }
    $a.name for ^5;
    is T.hi, 'hi', "the caller's class of the same name";
    is $a.name, 'Int', 'and the parameter';
}

# A callee writing the caller's variables by closure.
role W[::T] { method w(&c) { c(T); T } }
class WI does W[Int] { }
{
    my $seen;
    my $w = WI.new;
    $w.w({ $seen = $_ }) for ^5;
    is $seen.^name, 'Int', 'a block of the caller called from the body';
}

# Values as parameters.
role V[$n, :$k = 7] { method v() { $n * 10 + $k }; method up($by) { $n + $by } }
class V1 does V[1] { }
class V2 does V[2, :k(5)] { }
is twice({ V1.new.v ~ '/' ~ V2.new.v }), '"17/25"', 'value parameters';
is twice({ V1.new.up(1) + V2.new.up(1) }), '5', 'value parameters with an argument';

# A default for the parameter.
role D[::T = Num] { method d() { T.^name } }
class D1 does D { }
class D2 does D[Rat] { }
is twice({ D1.new.d ~ D2.new.d }), '"NumRat"', 'a default type';

# Mixed in at run time.
{
    my $m = 5 but R[Bool];
    is twice({ $m.name }), '"Bool"', 'a mixin';
}

# Redispatch.
role S[::T] { method who() { T.^name } }
class S1 does S[Int] { }
class S2 is S1 does S[Str] { method who() { 'S2' ~ callsame() } }
is twice({ S2.new.who }), '"S2Int"', 'reached by callsame';

# A role composing another with its own parameter.
role O[::T] does S[T] { method both() { T.^name ~ self.who } }
class O1 does O[Int] { }
is twice({ O1.new.both }), '"IntInt"', 'a role handing its parameter on';

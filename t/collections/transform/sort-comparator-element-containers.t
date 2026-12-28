# A comparator block runs on the values of the elements, whether or not an
# earlier statement left the elements in containers.
use Test;

my @words = <pear fig apple kiwi date>;
my %len = @words.map({ $_ => .chars });
my @by-len = <fig date kiwi pear apple>;

is-deeply @words.sort({ %len{$^a} <=> %len{$^b} || $^a cmp $^b }).List, @by-len.List, 'plain elements';
my %seen = @words.map({ $_, 1 }).flat;
is-deeply @words.sort({ %len{$^a} <=> %len{$^b} || $^a cmp $^b }).List, @by-len.List, 'after a map that handed out the elements';
for @words.kv -> $i, $w { }
is-deeply @words.sort({ %len{$^b} <=> %len{$^a} || $^b cmp $^a }).List, @by-len.reverse.List, 'reversed, after .kv';
is-deeply @words.sort(-> $a, $b { %len{$a} <=> %len{$b} || $a cmp $b }).List, @by-len.List, 'a pointy block';
is-deeply @words.sort(-> Str $a, Str $b { %len{$a} <=> %len{$b} || $a cmp $b }).List, @by-len.List, 'typed parameters';
is-deeply @words.sort(-> \a, \b { %len{a} <=> %len{b} || a cmp b }).List, @by-len.List, 'sigilless parameters';
is-deeply @words.sort(-> $a is copy, $b { $a ~= ''; %len{$a} <=> %len{$b} || $a cmp $b }).List, @by-len.List, 'is copy';
is-deeply @words, [<pear fig apple kiwi date>], 'the array keeps its order';

# Comparators that see the containers.
{
    my @n = 3, 1, 2;
    for @n.kv -> $i, $v { }
    my $r = @n.sort(-> $a is rw, $b is rw { $a <=> $b });
    is-deeply $r.List, (1, 2, 3), 'is rw parameters';
    my @m = 1, 1;
    for @m.kv -> $i, $v { }
    @m.sort(-> $a is rw, $b is rw { $a += 10; $b += 10; 0 }).elems;
    is-deeply @m, [11, 11], 'an rw comparator writes the elements';
    dies-ok { my @k = 2, 1; @k.sort(-> $a, $b { $a = 3; 0 }).elems }, 'a read-only parameter stays read-only';
}

# Elements that are lists, pairs and objects.
{
    my @o = (2, 'b'), (1, 'z'), (2, 'a');
    for @o.kv -> $i, $v { }
    is-deeply @o.sort({ $^a[0] <=> $^b[0] || $^a[1] cmp $^b[1] }).List, ((1, 'z'), (2, 'a'), (2, 'b')), 'lists';
    my @arr = [3, 1], [1, 1, 1], [2];
    for @arr.kv -> $i, $v { }
    is-deeply @arr.sort({ $^a.elems <=> $^b.elems || 0 })>>.elems.List, (1, 2, 3), 'arrays';
    my %h = a => 2, b => 1, c => 2;
    is-deeply %h.sort({ $^y.value <=> $^x.value || $^x.key cmp $^y.key })>>.key.List, <a c b>, 'pairs of a hash';
    my @p = (x => 2), (y => 1);
    is-deeply @p.sort({ $^a.value <=> $^b.value || 0 })>>.key.List, <y x>, 'pairs in an array';
    class P { has $.n }
    my @ob = P.new(n => 2), P.new(n => 1);
    is-deeply @ob.sort({ $^a.n <=> $^b.n || 0 })>>.n.List, (1, 2), 'objects';
}

# The block's other ways out.
{
    my @n = 3, 1, 2;
    my $calls = 0;
    @n.sort({ $calls++; $^a <=> $^b }).elems;
    ok $calls >= 2, 'a captured counter counts the calls';
    throws-like { @n.sort({ die "no" if $^a == 2 || $^b == 2; 0 }).elems }, X::AdHoc, message => 'no', 'an error ends the sort';
    sub first-of(@a) { @a.sort({ return 42 if $^a == 1 || $^b == 1; 0 }).elems; 0 }
    is first-of(@n), 42, 'return leaves the routine';
    my $k = 0;
    is-deeply @n.sort({ $k = -$_; $k }).List, (3, 2, 1), 'a key block that answers one captured variable';
    is-deeply @n.sort({ $^a > $^b }).List, (1, 2, 3), 'a Bool answer';
    is-deeply @n.sort({ $^b <=> $^a || 0 }, :k).List, (0, 2, 1), ':k';
}

# `<=>` on pairs of plain numbers.
{
    my @v = 1, 2, 1.5, 0.5, 1e0, 2.5e0, -3, 10**30, Inf, -Inf, <1/3>;
    my sub op($a, $b) { $a <=> $b }
    for @v -> $a {
        is-deeply @v.map({ op($a, $_) }).List,
            @v.map({ $a < $_ ?? Less !! $a > $_ ?? More !! Same }).List, "$a against each";
    }
    is-deeply op(NaN, 1), Nil, 'NaN against an Int';
    is-deeply op(1e0, NaN), Nil, 'a Num against NaN';
    is-deeply op(NaN, NaN), Nil, 'NaN against NaN';
    is-deeply op(0e0, -0e0), Same, 'both zeros';
    is-deeply op(True, 0), More, 'a Bool';
    is-deeply op("10", 9), More, 'a Str';
    is-deeply op(<5>, 5), Same, 'an allomorph';
    ok op(1 | 3, 2) ~~ Junction, 'a Junction threads';
    throws-like { op(Int, 1) }, Exception, 'a type object';
}
{
    my class V { has $.n }
    multi infix:«<=>»(V $a, V $b) { $b.n <=> $a.n }
    is-deeply (V.new(n => 1), V.new(n => 3), V.new(n => 2)).sort({ $^a <=> $^b || 0 })>>.n.List, (3, 2, 1), 'a user <=>';
    is 1 <=> 2, Less, 'and numbers beside it';
}
# A block's parameters are bound, whatever its body looks like.
{
    my @kv = (a => 3), (b => 9), (c => 1);
    throws-like { @kv.sort(-> Int $x { $x.value }).List }, X::TypeCheck::Binding::Parameter, 'a typed key parameter';
    throws-like { (3, 'a', 1).sort(-> Int $x, Int $y { $x cmp $y }).List }, X::TypeCheck::Binding::Parameter, 'typed comparator parameters';
    throws-like { @kv.sort(-> $x where { .value < 5 } { $x.value }).List }, X::TypeCheck::Binding::Parameter, 'a where clause';
    is-deeply (3, 1, 2).sort(-> Int $x, Int $y { $y <=> $x }).List, (3, 2, 1), 'types that match';
    is-deeply @kv.sort(-> Pair $x { $x.value }).map(*.key).List, <c a b>, 'a class that matches';
    sub by($p) { $p.value }
    &by.wrap(-> $p { -callsame });
    is-deeply @kv.sort(&by).map(*.key).List, <b a c>, 'a wrapped key routine';
    is @kv.max(&by).key, 'c', 'max with one';
}
done-testing;

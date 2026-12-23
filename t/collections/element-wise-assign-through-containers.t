use Test;

# An element-wise assignment (`»+=»`, `X+=`, `Z=`) stores through the
# containers its left side denotes, whatever expression that is (#23204).

plan 61;

sub with-array(&code, $expected, $desc) {
    my @a = 1, 2, 3;
    code(@a);
    is-deeply @a.List, $expected, $desc;
}

# Hyper operators
with-array { @^a.values »+=» 1 },        (2, 3, 4),   '.values »+=»';
with-array { @^a.grep(* > 1) »+=» 1 },   (1, 3, 4),   '.grep »+=»';
with-array { @^a.head(2) »+=» 1 },       (2, 3, 3),   '.head »+=»';
with-array { @^a.reverse »=» 1 },        (1, 1, 1),   '.reverse »=»';
with-array { @^a[0, 1] »+=» 1 },         (2, 3, 3),   'a slice »+=»';
with-array { @^a.values >>~=>> "x" },    ("1x", "2x", "3x"), '.values >>~=>>';
with-array { @^a.self »+=» 1 },          (2, 3, 4),   '.self »+=»';
with-array { @^a.pairs».value »+=» 1 },  (2, 3, 4),   '.pairs».value »+=»';
with-array { @^a.pairs »+=» 1 },         (2, 3, 4),   '.pairs »+=»';
with-array { @^a.values «=« (9,) },      (9, 2, 3),   'a shorter right side of «=«';
with-array { @^a.values «+=« (1, 2, 3, 4) }, (6, 4, 6), 'a longer right side of «+=« cycles';

# X and Z
with-array { @^a.values X+= 1 },         (2, 3, 4),   '.values X+=';
with-array { @^a.values X+= 1, 2 },      (4, 5, 6),   'X+= applies every right value';
with-array { @^a.sort X+= 1 },           (2, 3, 4),   '.sort X+=';
with-array { @^a.values X= 5 },          (5, 5, 5),   '.values X=';
with-array { @^a.values Z= 5, 6 },       (5, 6, 3),   '.values Z=';
with-array { @^a.values Z+= 1, 2 },      (2, 4, 3),   '.values Z+= stops at the shorter side';
with-array { @^a.values Zmax= 9, 0 },    (9, 2, 3),   '.values Zmax=';
with-array { @^a[0, 1] X~= "x" },        ("1x", "2x", 3), 'a slice X~=';
with-array { @^a[0, 1] Z= 5, 6 },        (5, 6, 3),   'a slice Z=';
with-array { @^a[1] X+= 1 },             (1, 3, 3),   'an element X+=';

{
    my %h = a => 1, b => 2;
    %h.values »=» 7;
    is-deeply %h, (my % = a => 7, b => 7), '%h.values »=»';
    %h.values X+= 1;
    is-deeply %h, (my % = a => 8, b => 8), '%h.values X+=';
    %h{*} X+= 1;
    is-deeply %h, (my % = a => 9, b => 9), '%h{*} X+=';
    %h<a z> X+= 1;
    is-deeply %h, (my % = a => 10, b => 9, z => 1), 'a missing key of a slice X+=';
    %h<a y> »+=» 1;
    is-deeply %h, (my % = a => 11, b => 9, z => 1, y => 1), 'a missing key of a slice »+=»';
    (%h.pairs».value) »=» 0;
    is-deeply %h, (my % = a => 0, b => 0, z => 0, y => 0), '(%h.pairs».value) »=»';
    dies-ok { %h.kv X+= 1 }, 'a key is no container';
}

# Nested structures
{
    my %n = x => [1, [2, 3]], y => { k => 5 };
    %n.values »+=» 1;
    is-deeply %n, (my % = x => [2, [3, 4]], y => { k => 6 }), 'a hyper descends';
    my @a = [1, 2], [3, 4];
    @a[0] X+= 1;
    is-deeply @a, [3, [3, 4]], 'X takes an itemized element as one';
    @a = [1, 2], [3, 4];
    @a[0] »+=» 1;
    is-deeply @a, [[2, 3], [3, 4]], '»+=» descends into an element';
    @a[*;0] »+=» 1;
    is-deeply @a, [[3, 3], [4, 4]], 'a multi-dimensional slice »+=»';
    @a[*;0] X+= 1;
    is-deeply @a, [[4, 3], [5, 4]], 'a multi-dimensional slice X+=';
}

# A list of variables
{
    my ($x, $y) = 1, 2;
    my \l = ($x, $y);
    l »+=» 1;
    is "$x $y", "2 3", 'a sigilless list »+=»';
    l X+= 1;
    is "$x $y", "3 4", 'a sigilless list X+=';
    l Z= 7, 8;
    is "$x $y", "7 8", 'a sigilless list Z=';
    ($x, $y).reverse Z+= 10, 20;
    is "$x $y", "27 18", 'a reversed list Z+=';
}

# Attributes and routines
{
    class C { has $.x is rw = 5; has @.a; has %.h }
    my $c = C.new(a => (1, 2), h => (k => 1,));
    $c.a X+= 1;
    is-deeply $c.a, [2, 3], 'an @ attribute X+=';
    $c.a »+=» 1;
    is-deeply $c.a, [3, 4], 'an @ attribute »+=»';
    $c.a Z= 7, 8;
    is-deeply $c.a, [7, 8], 'an @ attribute Z=';
    $c.a[0, 1] »+=» 1;
    is-deeply $c.a, [8, 9], 'a slice of an attribute »+=»';
    $c.a[0] X+= 1, 2;
    is-deeply $c.a, [11, 9], 'an element of an attribute X+=';
    $c.h »+=» 1;
    is-deeply $c.h, (my % = k => 2), 'a % attribute »+=»';
    $c.x X+= 1;
    is $c.x, 6, 'an rw accessor X+=';
    $c.x »+=» 1;
    is $c.x, 7, 'an rw accessor »+=»';
    my @a = 1, 2;
    sub f() { @a }
    f() X+= 1;
    f() »+=» 1;
    is-deeply @a, [3, 4], 'the array a routine returns';
}

# The left side is evaluated once, and the value is the results
{
    my $i = 0;
    my @a = 1, 2;
    @a[$i++] X+= 5;
    is-deeply (@a, $i), ([6, 2], 1), 'the subscript of X+= runs once';
    $i = 0;
    @a[$i++, 1] »+=» 5;
    is-deeply (@a, $i), ([11, 7], 1), 'the subscript of »+=» runs once';
    @a = 1, 2;
    is (@a.values X+= 1, 2).join(' '), '2 4 3 5', 'the value of X+=';
    is (@a.values »+=» 1).join(' '), '5 6', 'the value of »+=»';
    @a = 1, 2;
    is (@a.values «+=« (1, 2, 3)).join(' '), '5 4 5', 'the value of a cycling «+=«';
}

# What is no container is immutable, and a typed element checks
{
    throws-like { (1, 2) »+=» 1 }, X::Assignment::RO, 'a literal list »+=»';
    throws-like { (1, 2) X+= 1 }, X::Assignment::RO, 'a literal list X+=';
    throws-like { my @a = 1, 2; @a.map(* + 1) »+=» 1 }, X::Assignment::RO, 'computed values';
    lives-ok { (1, 2) Z+= () }, 'nothing to assign';
    throws-like { my Int @a = 1, 2; @a.values »=» "x" }, X::TypeCheck::Assignment, 'a typed element »=»';
    throws-like { my Int @a = 1, 2; @a.values X~= "x" }, X::TypeCheck::Assignment, 'a typed element X~=';
}

# A slice bound to a name holds the containers of missing elements too.
{
    my @a = 1;
    my \x = @a[0, 2];
    x X= 5;
    is-deeply @a.raku, '[5, Any, 5]', 'x X= 5 through a bound slice';
    x[1] = 6;
    is-deeply @a[2], 6, 'an element of the bound slice';
    my @b;
    my \y = @b[1, 2];
    y[0] = 5;
    is-deeply @b.raku, '[Any, 5]', 'the first write creates the element';
    my %h;
    my \z = %h<a b>;
    z[0] = 5;
    is-deeply %h, {a => 5}, 'a missing hash value';
}

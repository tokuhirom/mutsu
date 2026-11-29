use Test;

# `Class.new(k => "lit", n => 1 + 2)`: every named argument travels
# out-of-band, and once the construction lane holds the class the site
# constructs from the keys and values without building Pairs. Each call in a
# loop must construct exactly what the Pair route constructs.

plan 16;

class A {
    has $.s;
    has $.n = 42;
    has Int $.i;
    has @.a;
    has %.h;
    has $.r is rw;
}

sub make-many(&f) { (^5).map({ f() }).List }

my @x = make-many({ A.new(s => "x", i => 1 + 1) });
is @x.map(*.s).join, "xxxxx", 'a literal value on every call';
is @x.map(*.i).join, "22222", 'an infix value on every call';
is @x.map(*.n).join, "4242424242", 'an attribute default fills an unpassed attribute';
ok [!===] (@x[0], @x[1]), 'each call makes a fresh object';

my @l = make-many({ A.new(a => (1, 2, 3), h => %(k => 1)) });
is @l[4].a.elems, 3, 'a list value fills an @ attribute';
is @l[4].h<k>, 1, 'a hash value fills a % attribute';
@l[0].a.push(9);
is @l[1].a.elems, 3, 'the @ attributes are separate containers';

my @r = make-many({ A.new(r => "rw" ~ "x") });
@r[0].r = "changed";
is @r[1].r, "rwx", 'an rw attribute is per object';

my @u = make-many({ A.new(s => "u", unknown => 5) });
is @u[4].s, "u", 'an unknown named argument is ignored';

my @e;
for ^5 { @e.push: (try A.new(i => "not an Int")) // $!.^name }
is @e[4], "X::TypeCheck::Assignment", 'a type check failure raises on every call';

my @n = make-many({ A.new(n => Nil) });
is @n[4].n.raku, 'Any', 'an explicit Nil stores the container default';

class B is A { has $.extra = "e" }
my @b = make-many({ B.new(s => "b", extra => "E") });
is @b[4].s ~ @b[4].extra, "bE", 'a subclass';

class T {
    has $.v;
    has $.seen;
    submethod TWEAK(:$v) { $!seen = "tweak:$v" }
}
my @t = make-many({ T.new(v => "t" ~ 1) });
is @t[4].seen, "tweak:t1", 'a class with TWEAK still runs it';

class Req { has $.must is required }
my @q;
for ^5 { @q.push: (try Req.new(other => 1)) // $!.^name }
is @q[4], "X::Attribute::Required", 'a missing required attribute raises on every call';

my @j = make-many({ A.new(s => 1|2) });
isa-ok @j[4].s, Junction, 'a Junction value is stored as is';

my @m = make-many({ A.new(s => "a", s => "b") });
is @m[4].s, "b", 'the last of two same-keyed arguments wins';

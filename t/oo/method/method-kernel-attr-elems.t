use Test;

# A method whose body counts an @/% attribute (`@!a.elems`) is answered
# without a frame; every count matches the frame's.

plan 8;

class C {
    has @.a;
    has %.h;
    method na { @!a.elems }
    method nh { %!h.elems }
    method both { @!a.elems + %!h.elems }
    method grow($x) { @!a.push($x); %!h{$x} = 1 }
}

my $c = C.new(a => [1, 2, 3], h => {x => 1});
my $ok = True;
for ^3000 -> $i {
    $ok = False unless $c.na == 3 + $i && $c.nh == 1 + $i && $c.both == 4 + 2 * $i;
    $c.grow("k$i");
}
ok $ok, 'counts follow every push and store';

class L { has @.a = 1..*; method n { @!a.elems } }
my $l = L.new;
for ^20 { try $l.n }
throws-like { $l.n }, X::Cannot::Lazy, 'a lazy array attribute still refuses .elems';

class S { has @.a[3]; method n { @!a.elems } }
my $s = S.new;
my $sn;
for ^2000 { $sn = $s.n }
is $sn, 3, 'a shaped array attribute counts its first dimension';

role R { method elems { 42 } }
class M { has @.a; method n { @!a.elems } }
my $m = M.new(a => [1, 2]);
my $mn;
for ^2000 { $mn = $m.n }
is $mn, 2, 'plain array attribute before a role is mixed in';
$m.a does R;
is $m.n, 42, 'a role mixed into the attribute array answers its own elems';

class E { has %.h; method n { %!h.elems } }
my $e = E.new;
my $en;
for ^2000 { $en = $e.n }
is $en, 0, 'an empty hash attribute counts 0';

class P { has @.a; method n { @!a.elems } }
class Q is P { }
my $q = Q.new(a => [7, 8, 9, 10]);
my $qn;
for ^2000 { $qn = $q.n }
is $qn, 4, 'inherited method on a subclass instance';

my $p = P.new(a => [1]);
my $pn;
for ^2000 { $pn = $p.n + $q.n }
is $pn, 5, 'two classes at one site';

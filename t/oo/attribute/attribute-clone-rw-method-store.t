use Test;

plan 9;

class C {
    has @!r;
    has %!h;
    has $.x;
    method r() is rw { @!r }
    method h() is rw { %!h }
    method get { @!r }
    method hash { %!h }
}

my $o = C.new;
$o.get.push: 1;
$o.hash<k> = 1;
my $t = $o.clone(x => 1);
$t.r = (7,);
$t.h = { k => 7 };
is-deeply $o.get, [1], 'an rw method store detaches the clone array';
is-deeply $t.get, [7], 'the clone receives the array assignment';
is-deeply $o.hash, { k => 1 }, 'an rw method store detaches the clone hash';
is-deeply $t.hash, { k => 7 }, 'the clone receives the hash assignment';

my $u = $o.clone(x => 2);
$o.r = (9,);
is-deeply $u.get, [1], 'an rw method store in the original also detaches';

my $p = C.new;
$p.get.push: 3;
my $q = $p.clone;
$q.r = (4,);
is-deeply $p.get, [4], 'a plain clone keeps its shared array attribute';
is-deeply $q.get, [4], 'the plain clone observes its assignment';

class R {
    has @!r;
    has $.x;
    method r() is rw { return-rw @!r }
    method get { @!r }
}
my $a = R.new;
$a.get.push: 1;
my $b = $a.clone(x => 1);
$b.r = (8,);
is-deeply $a.get, [1], 'an explicit return-rw attribute store detaches';
is-deeply $b.get, [8], 'the return-rw clone receives the assignment';

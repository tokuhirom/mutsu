use Test;

# `Mu.clone` with twiddles gives the clone its own `@`/`%` attribute
# objects over the original's element buffer: a `push` or an element write
# shows through (JSON::RPC's `self.clone(:is_batch)`), a whole assignment
# detaches (Data::Dump::Tree's `self.clone(|%opts)` + `@!renderings = ()`).
# Without twiddles the attribute is simply shared.

plan 14;

class C {
    has @!r;
    has %!h;
    has $.address-from;
    method reset { @!r = (); %!h = () }
    method get { @!r }
    method hash { %!h }
    method g($v) {
        my $c = self.clone(:address-from(self));
        $c.reset;
        $c.get.push: $v;
        $c.hash<k> = $v;
        $c
    }
}

{
    my $o = C.new;
    $o.get.push: 'x';
    $o.hash<k> = 'x';
    my $a = $o.g('a');
    my $b = $o.g('b');
    is-deeply $a.get, ['a'], 'first twiddled clone keeps its own array';
    is-deeply $b.get, ['b'], 'second twiddled clone keeps its own array';
    is-deeply $o.get, ['x'], 'the original array is untouched';
    is-deeply ($a.hash<k>, $b.hash<k>, $o.hash<k>), <a b x>, 'hash attributes likewise';
}

{
    my $o = C.new;
    $o.get.push: 'x';
    my $c = $o.clone;
    $c.reset;
    $c.get.push: 'y';
    is-deeply $o.get, ['y'], 'a plain clone still shares its array attribute';
}

{
    class P { has @.r; has $.x }
    my $p = P.new(r => [1, 2]);
    my $q = $p.clone(x => 1);
    $q.r = (7,);
    is-deeply $p.r, [1, 2], 'public accessor assignment on a twiddled clone';
    is-deeply $q.r, [7], 'the clone got the new value';
    my $s = $p.clone(r => [5]);
    is-deeply ($p.r, $s.r), ([1, 2], [5]), 'twiddling the attribute itself';
}

{
    my $lines = do {
        class D {
            has @!lines;
            has $.w;
            method render($v) { @!lines = (); @!lines.push: $v; @!lines }
            method lines($v) { my $r = self.clone(:w(1)).render($v); $r.map({ "$_" }) }
        }
        my $d = D.new;
        $d.render('x');
        (<a b>.map: -> $v { $d.lines($v) }).map(*.join).join(',');
    };
    is $lines, 'a,b', 'lazy Seqs over twiddled clones keep their own lines';
}

{
    class Q { has @.r; has %.h; has $.x }
    my $c = Q.new(r => [1, 2], h => { a => 1 });
    my $t = $c.clone(x => 1);
    $t.r.push: 3;
    $t.r[0] = 9;
    $t.h<b> = 2;
    is-deeply $c.r, [9, 2, 3], 'push and element writes through a twiddled clone show through';
    is-deeply $c.h, { a => 1, b => 2 }, 'hash element writes show through';
    $t.r = (7,);
    is-deeply ($c.r, $t.r), ([9, 2, 3], [7]), 'a whole assignment then detaches the clone';
    $t.r.push: 8;
    is-deeply $c.r, [9, 2, 3], 'after detaching, the clone keeps its own array';
    my $u = $c.clone(x => 2);
    $c.r = (0,);
    is-deeply ($c.r, $u.r), ([0], [9, 2, 3]), 'a whole assignment in the original detaches it too';
}

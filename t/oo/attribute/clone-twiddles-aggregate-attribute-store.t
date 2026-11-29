use Test;

# `Mu.clone` with twiddles gives the clone its own `@`/`%` attribute
# objects, so a whole assignment in the clone leaves the original (and
# sibling clones) alone. Without twiddles the attribute stays shared
# (Data::Dump::Tree's `self.clone(|%opts)` + `@!renderings = ()`).

plan 9;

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

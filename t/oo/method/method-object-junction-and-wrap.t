use Test;

# A Junction passed through a Method object threads by the parameters of the
# object's own method, and a primed wrapped method runs its wrapper once.

class B {
    multi method mu(Int $x) { "int$x" }
    multi method mu(Str $x) { "str$x" }
    method o(Int $x) { "o$x" }
    method w(Mu $x) { $x.^name }
    method u($x, $y = 1) { "u$x$y" }
    method nm(:$n) { "n$n" }
    method sl(*@a) { @a.elems }
    multi method wm(Mu $x) { 'whole ' ~ $x.^name }
    multi method wm(Int $x) { "wi$x" }
    method jj(Junction $x) { 'J' }
}
class D is B {
    method o($x) { "D" }
    method w($x) { "Dw$x" }
}

my $b = B.new;
my $d = D.new;
my $j = any(1, 2);

my %base = mu => 'any("int1", "int2")', o => 'any("o1", "o2")', w => '"Junction"',
    u => 'any("u11", "u21")', sl => '1', wm => '"whole Junction"', jj => '"J"';
my %derived = |%base, o => 'any("D", "D")', w => 'any("Dw1", "Dw2")';

for %base.keys.sort -> $name {
    my &m = B.^lookup($name);
    my &dm = D.^lookup($name);
    my &p = &m.assuming($b);
    my $s = &m;
    for 1..3 -> $round {
        is m($b, $j).raku, %base{$name}, "$name: on its class, call $round";
        is m($d, $j).raku, %base{$name}, "$name: on a subclass, call $round";
        is dm($d, $j).raku, %derived{$name}, "$name: the subclass's own, call $round";
        is p($j).raku, %base{$name}, "$name: primed, call $round";
        is $b.$s($j).raku, %base{$name}, "$name: as \$obj.\$method, call $round";
    }
}

my &nm = B.^lookup('nm');
is nm($b, :n($j)).raku, 'any("n1", "n2")', 'a named Junction threads';
is B.^lookup('u')($b, $j, all(3, 4)).raku, 'all(any("u13", "u23"), any("u14", "u24"))',
    'two Junctions thread in order';

my &o = B.^lookup('o');
&o.wrap(method ($x) { 'W' ~ callsame });
my &po = &o.assuming($b);
is o($b, 1), 'Wo1', 'a wrapped method through its object';
is po(1), 'Wo1', 'primed, it runs the wrapper once';
is $b.o(1), 'Wo1', 'and so does the call by name';
&po.wrap(-> |c { 'P' ~ callsame });
is po(1), 'PWo1', 'a wrapper of the primed routine is its own';
is o($b, 1), 'Wo1', 'and not the method\'s';

done-testing;

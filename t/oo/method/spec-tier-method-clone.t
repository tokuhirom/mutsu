# `.clone` in a method that runs hot, and so in its compiled body.
my $n = 0;
my $failed = 0;
sub check($got, $want, $name) {
    my $ok = $got eqv $want;
    ++$failed unless $ok;
    say ($ok ?? 'ok ' !! 'not ok ') ~ ++$n ~ " - $name" ~ ($ok ?? '' !! " (got {$got.raku}, wanted {$want.raku})");
}
sub repeated(&run) {
    my $first = run();
    for ^2500 { my $now = run(); return $now unless $now eqv $first }
    $first
}

class P {
    has $.x = 1;
    has $.y is rw = 2;
    has Int $.int = 3;
    has $.small where * < 10 = 4;
    has @.items = 1, 2;
    has $!private = 'p';
    method private { $!private }
    method plain { self.clone }
    method with($v) { self.clone(x => $v) }
    method short($x) { self.clone(:$x) }
    method two($v) { self.clone(x => $v, y => $v + 1) }
    method list(*@l) { self.clone(items => @l) }
    method stored($v) { $!y = $v; self.clone.y }
    method stored-with($v) { $!y = $v; my $c = self.clone(x => 9); $c.x + $c.y }
    method hide($v) { $!private = $v; self.clone.private }
    method bad { self.clone(int => 'a') }
    method limit($v) { self.clone(small => $v).small }
    method of($o) { $o.clone(x => 7).x }
    method copy-of($o) { $o.clone }
    method loop { my $s = 0; for ^3 { $s = $s + self.clone(x => $_).x }; $s }
}
class Own { has $.x = 1; method clone(*%h) { 'own' ~ %h.elems } }
class Kid is P { has $.z = 5 }
class Tweaked { has $.x = 1; submethod TWEAK { $!x = $!x + 1 } }

my $p = P.new;
check (repeated { my $c = $p.plain; ($c.x, $c.y, $c.items.List, $c.private) }), (1, 2, (1, 2), 'p'), 'a plain clone';
check $p.plain === $p, False, 'is another object';
check $p.plain.WHAT === P, True, 'of the same class';
check (repeated { $p.with(5).x }), 5, 'an attribute given anew';
check $p.x, 1, 'and the original keeps its own';
check (repeated { $p.short(6).x }), 6, ':$x';
check (repeated { my $c = $p.two(6); $c.x, $c.y }).List, (6, 7), 'two attributes';
check (repeated { $p.list(4, 5, 6).items.List }), (4, 5, 6), 'an array attribute';
{
    my $c = $p.plain;
    $c.y = 40;
    check $p.y, 2, 'a store in the clone stays there';
}
check (repeated { P.new.stored(8) }), 8, 'a store before the clone is seen';
check (repeated { P.new.stored-with(8) }), 17, 'also with an attribute given';
check (repeated { P.new.hide('q') }), 'q', 'a private one';
my $caught = 0;
for ^2500 { try $p.bad; ++$caught if $! ~~ X::TypeCheck }
check $caught, 2500, 'a value of the wrong type';
check (repeated { $p.limit(5) }), 5, 'a where that holds';
check (try { $p.limit(50) }) // 'refused', 'refused', 'and one that does not';
check (repeated { $p.of(P.new) }), 7, 'another object';
check $p.of(Kid.new(x => 3)), 7, 'of a subclass';
check $p.copy-of(Kid.new(z => 8)).z, 8, 'which keeps its attributes';
check (repeated { $p.copy-of(Own.new) }), 'own0', "a class's own clone";
check $p.copy-of(Tweaked.new).x, 2, 'TWEAK does not run again';
check $p.copy-of([1, 2]), [1, 2], 'an Array';
check $p.copy-of(P) === P, True, 'a type object';
check (repeated { $p.loop }), 3, 'in a loop';

say "1..$n";
exit $failed ?? 1 !! 0;

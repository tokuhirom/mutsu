use Test;

# What `also` applies to when it is written in a nested block, `is hidden` on
# a grammar with `.^hidden` / `.^hides`, and unknown traits on a sub (#23411).

plan 29;

sub in-if      { if 1 { also is rw }; my $x }
sub in-block   { { also is rw }; my $x }
sub in-for     { for 1 { also is rw }; my $x }
sub in-closure { my $c = { also is rw; 1 }; my $x }
sub in-pointy  { my $c = -> $x { also is rw; 1 }; my $x }
sub in-do      { my $c = do { also is rw; 1 }; my $x }
sub in-term(\x) { if 1 { also is rw }; my $x }
ok &in-if.rw,      '`also is rw` in an `if`';
ok &in-block.rw,   '... in a bare block';
ok &in-for.rw,     '... in a `for`';
ok &in-closure.rw, '... in a closure';
ok &in-pointy.rw,  '... in a pointy block';
ok &in-do.rw,      '... in a `do` block';
ok &in-term.rw,    '... in a sub with a sigilless parameter';

sub outer {
    sub inner { if 1 { also is rw } }
    my $anon = sub { if 1 { also is rw } };
    (&inner.rw, $anon.rw)
}
is-deeply outer(), (True, True), 'the innermost routine takes the trait';
nok &outer.rw, '... and the outer one does not';

role R { }
class Base { }
class Does { { also does R } }
class Child { if 1 { also is Base } }
class Methods {
    method m { if 1 { also is rw }; 1 }
    method n($x) { if 1 { also is rw }; 1 }
}
ok Does ~~ R, '`also does` in a block of a class';
ok Child ~~ Base, '`also is Parent` in a block of a class';
ok Methods.^find_method('m').rw, '`also is rw` in a block of a method';
ok Methods.^find_method('n').rw, '... of a method with a signature';

sub with-class {
    my class Point { if 1 { also is rw }; has $.x }
    my $p = Point.new(x => 1);
    $p.x = 3;
    $p.x
}
is with-class(), 3, 'a class in a routine takes its own `also is rw`';
nok &with-class.rw, '... and the routine does not';

class Hidden is hidden { }
class Heir is Hidden { }
class Other { }
class Hider is Other hides Base { }
is Hidden.^hidden, 1, '.^hidden of a class that `is hidden`';
is Heir.^hidden, 0, '... of its child';
is Int.^hidden, 0, '... of a core class';
is Hider.^hides.map(*.^name).join(' '), 'Base', '.^hides names the parent given with `hides`';
is Other.^hides.elems, 0, '... and is empty without one';
is Hider.^hidden, 0, '`hides` does not make the class hidden';

grammar G is hidden { token TOP { a } }
grammar H { also is hidden; token TOP { a } }
grammar I { { also is hidden }; token TOP { a } }
is G.^hidden, 1, '`is hidden` on a grammar';
is H.^hidden, 1, '`also is hidden` in a grammar';
is I.^hidden, 1, '... in a block of a grammar';
is ~G.parse('a'), 'a', 'the grammar still parses';

sub refuses($code, $what) {
    my $run = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $run.out.slurp(:close);
    my $err = $run.err.slurp(:close);
    ok $out eq '' && $err.contains("Can't use unknown trait 'is' -> 'nosuch'"), $what;
}
refuses 'sub f is nosuch { }; say 1', 'an unknown trait on a sub';
refuses 'sub f is nosuch(3) { }; say 1', '... with an argument';
refuses 'multi f($x) is nosuch { }; say 1', '... on a multi';
refuses 'use Test; sub f is nosuch { }; say 1', '... when a module has a trait handler';

use v6;
use Test;

# A named alias (`:d(:$directed)`) is another name for one argument: the
# remembered winner of a multi method depends on its type, never its value.

plan 13;

class Graph {
    multi method add(Str:D $a, Str:D $b, Numeric:D $w = 1, Bool:D :d(:$directed) = False) {
        "edge $a $b $w {$directed.gist}"
    }
    multi method add(@edges, Bool:D :d(:$directed) = False) { "list {@edges.elems} {$directed.gist}" }
    multi method kind(Int :n(:$num)!) { "int $num" }
    multi method kind(Str :n(:$num)!) { "str $num" }
    multi method deep(:a(:b(:$c))! where { $_ > 5 }) { "big $c" }
    multi method deep(:a(:b(:$c))!) { "any $c" }
    multi method lit(:x(:$y)! where 1) { 'one' }
    multi method lit(:x(:$y)!) { "other $y" }
}

my $g = Graph.new;
for ^3 { $g.add('a', 'b', :directed) }
is $g.add('a', 'b', :directed), 'edge a b 1 True', 'inner name';
is $g.add('a', 'b', :!directed), 'edge a b 1 False', 'the other value of the same type';
is $g.add('a', 'b', :d), 'edge a b 1 True', 'outer name';
is $g.add('a', 'b', 2), 'edge a b 2 False', 'no named argument';
is $g.add(['a', 'b'], :d), 'list 2 True', 'the other candidate';
is ($g.kind(n => 1), $g.kind(num => 'x'), $g.kind(n => 'y'), $g.kind(num => 2)).join('|'),
    'int 1|str x|str y|int 2', 'the alias picks by its type under every name';
is ($g.deep(a => 9), $g.deep(b => 1), $g.deep(c => 9), $g.deep(a => 1)).join('|'),
    'big 9|any 1|big 9|any 1', 'a `where` on the parameter is asked on every call';
is ($g.lit(x => 1), $g.lit(y => 2), $g.lit(x => 3), $g.lit(y => 1)).join('|'),
    'one|other 2|other 3|one', 'a literal `where` too';

class Swap {
    has $.v is rw;
    method bump($x is rw) { $x++ }
    method same($x) { $x }
    method through(Swap $o) { $o.bump($!v); $o.same($!v); $!v }
}
my $s = Swap.new(v => 1);
my $o = Swap.new(v => 0);
is (^400).map({ $s.through($o) }).tail, 401, 'an `is rw` method still gets the attribute';

class Late { method bump($x) { $x } }
class Uses { has $.v is rw = 1; method go($o) { $o.bump($!v); $!v } }
my $u = Uses.new;
$u.go(Late.new) for ^400;
is $u.v, 1, 'a read-only method leaves it alone';
class Writes { method bump($x is rw) { $x = 7 } }
is $u.go(Writes.new), 7, 'a class whose method of that name writes gets the container';
is $u.go(Late.new), 7, '... and the read-only one still reads it';
is $u.v, 7, 'the attribute kept the write';

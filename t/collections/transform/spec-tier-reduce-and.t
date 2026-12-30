# `[&&]`/`[||]` over a mapped list, `.map` over a Range or over rows, `my @r = |@x`,
# `>>.WHICH.join`, and a read-only accessor asked for a container, in compiled bodies.
use Test;

plan 65;

class R { has UInt $.dim = 2; has $.free is rw = 3; has @.l = 1, 2 }
class M {
    has UInt:D $.n is rw = 2;
    has %!p = a => [[1e0, 2e0], [2e0, 1e0]], h => { x => 1 };
    has @!f = 1, 2;

    method all-pos(@g)      { [&&] @g.map(* >= 0) }
    method any-neg(@g)      { [||] @g.map(* < 0) }
    method last(@g)         { [&&] @g.map(* + 1) }
    method first(@g)        { [||] @g.map(* - 1) }
    method ordered(@g is copy) {
        return 'bad' unless [&&] @g.map(* >= 0)
                && [&&] (1 ..^ self.n).map({ @g[$_ - 1] >= @g[$_] });
        'good'
    }
    method either(@g)       { [||] @g.map(* < 0) || @g.elems > 2 }
    method square(@g, $n)   { ([&&] @g.map(*.elems == $n) && @g.elems >= 2).so }
    method column(@g, $i)   { my @c = @g.map(*.[$i]); @c }
    method firsts(@g)       { my @c = @g.map({ .[0] }); @c }
    method spans($a, $b)    { ($a .. $b).map(* * 2).sum ~ ' ' ~ ($a ^..^ $b).map(* * 2).join(',') ~ ' ' ~ ($a ^.. $b).map({ $_ }).elems }
    method slipped($k)      { my @r = |%!p{$k}; @r.push(9); @r.elems }
    method copied(@g)       { my @r = |@g; @r[0] = 'z'; @g[0] ~ @r[0] ~ @r.elems }
    method key(@g)          { @g>>.WHICH.join('|') }
    has @.rows = [1, 2], [3, 4];
    method rows-of($n)      { my @r = @!rows; @r.push([$n, $n]); return @r }
    method listed($n)       { (1, $n, 3) }
    method item($n)         { my $x = [1, $n]; $x }
    method none($n)         { [] }
    method over-rows($n)    { my $s = 0; for self.rows-of($n) -> @r { $s += @r[0] * @r[1] }; $s }
    method over-row($n)     { my $s = ''; for self.rows-of($n) -> $r { $s ~= $r.elems }; $s }
    method over-list($n)    { my $s = 0; for self.listed($n) -> $x { $s += $x }; $s }
    method over-item($n)    { my $s = 0; for self.item($n) -> $x { $s += $x.elems }; $s }
    method over-none($n)    { my $s = 0; for self.none($n) -> $x { $s += 1 }; $s }
    method over-range($n)   { my $s = 0; for self.span($n) -> $x { $s += $x }; $s }
    method span($n)         { 1..$n }
    method nested($n)       { my $s = 0; for self.rows-of($n) -> @r { for self.listed($n) -> $x { next if $x == 1; $s += $x * @r[0] } }; $s }
    method stops($n)        { for self.rows-of($n) -> @r { return @r[1] if @r[0] == 3 }; 0 }
    method alias(@g)        { my @r = @g; @r[0][0] = 7; @g[0][0] }
    method apart(@g)        { my @r = |@g; @r.pop; @r[0] = 5; @g.elems ~ @g[0].elems }
    method five($n)         { $n }
    method unsigned($n)     { my UInt:D $x = self.five($n); $x = $x * 2; $x -= 1; $x }
    method below($n)        { my UInt $x = $n; try { $x = $x - 3 }; $x }
    method down($n)         { my UInt:D $x = $n; try { $x-- }; $x }
    method big($n)          { my UInt $x = $n; $x = $x * 10; $x }
    method junctions($n)    { my $s = 0; for (any(1, 2), $n) -> $x { $s++ }; $s }
    method chain(@g, $n)    { ([&&] @g.map(*.elems == $n) && @g.elems >= 2 && [&&] @g.map(*.end == $n - 1) && self.n == 2).so }
    method sums(@g)         { my Numeric $s = 0e0; my Numeric $t; my Int $c = 0; for @g -> $x { $s += $x; $t *= $x; $c += 1 }; "$s $t $c" }
    method misfit(@g)       { my Int $c = 0; try { for @g -> $x { $c += $x } }; $c }
    has %!seen;
    method !visited(@g, $k --> Array:D) {
        my @all;
        if %!seen{$k}:exists { my @was = |%!seen{$k}; return @was }
        sub visit(@r) { @all.push(@r) }
        visit(@g.Array); visit([@g.reverse]);
        %!seen{$k} = @all;
        @all
    }
    method visits(@g is copy, $k) { my $s = ''; for self!visited(@g, $k) -> @r { $s ~= @r.join('-') ~ ' ' }; $s }
    method !bump(@g, $n)    { sub more { @g.push($n) }; more(); @g.elems }
    method bumps($n)        { my @l = 1, 2; my $e = self!bump(@l, $n); "$e {@l.join(',')}" }
    method !hold(@g, $x)    { sub twice { $x * 2 }; @g[0] = twice(); $x }
    method holds($n)        { my @l = 1, 2; my $v = $n; my $r = self!hold(@l, $v); $v++; "$r $v {@l.join(',')}" }
    method shifted(@g, Numeric:D :$offset = 0, :$by) { my @p = @g.map(* + $offset); my @q = @g.map({ $_ * ($by // 1) }); "@p[] @q[]" }
    method shift-sum(@g, Int :$n!) { @g.map(* + $n).sum }
    method dims($r)         { $r.dim == self.n }
    method rw($r)           { $r.free == self.bump($r) }
    method bump($r)         { $r.free = $r.free + 1; $r.free }
}

my $m = M.new;
sub runs(&c) { my $last; $last = c() for ^400; $last }

is-deeply runs({ $m.all-pos([1, 2]) }), True, '[&&] of a mapped list';
is-deeply runs({ $m.all-pos([1, -2, 3]) }), False, '... with a false one';
is-deeply runs({ $m.all-pos([]) }), True, '... of nothing';
is-deeply runs({ $m.any-neg([1, 2]) }), False, '[||] of a mapped list';
is-deeply runs({ $m.any-neg([1, -2, 3]) }), True, '... with a true one';
is-deeply runs({ $m.any-neg([]) }), False, '... of nothing';
is-deeply runs({ $m.last([1, 2, 3]) }), 4, '[&&] answers its last element';
is-deeply runs({ $m.last([1, -1, 3]) }), 0, '... or the first false one';
is-deeply runs({ $m.first([1, 5, 7]) }), 4, '[||] answers the first true element';
is-deeply runs({ $m.first([1, 1]) }), 0, '... or the last one';
is runs({ $m.ordered([3e0, 2e0]) }), 'good', '[&&] applied to a whole condition';
is runs({ $m.ordered([2e0, 3e0]) }), 'bad', '... whose right side is false';
is runs({ $m.ordered([-2e0, -3e0]) }), 'good', '... whose left side is a list, true whatever is in it';
is-deeply runs({ $m.either([1, 2]) }), False, '[||] before an ||: the list is true, its elements are not';
is-deeply runs({ $m.either([1, -2]) }), True, '... and one is';
is-deeply runs({ $m.either([]) }), False, '... and there is none';
is-deeply runs({ $m.square([[1, 2], [3, 4]], 2) }), True, 'a block that asks rows for their size';
is-deeply runs({ $m.square([[1, 2],], 2) }), False, '... with too few rows';
is-deeply runs({ $m.column([[1, 2], [3, 4]], 1) }), [2, 4], 'a column of rows';
is-deeply runs({ $m.column([(1, 2), (3, 4)], 0) }), [1, 3], '... of Lists';
is-deeply runs({ $m.column([5, 6], 0) }), [5, 6], '... of plain numbers';
is-deeply runs({ $m.firsts([['a', 'b'], ['c']]) }), ['a', 'c'], 'the first of each row';
is-deeply runs({ $m.column([[1, [2, 3]], [4, [5]]], 1) }), [[2, 3], [5]], 'a column of Arrays';
is runs({ $m.spans(1, 4) }), '20 4,6 3', 'mapped Ranges';
is runs({ $m.spans(4, 1) }), '0  0', '... with nothing in them';
is runs({ $m.slipped('a') }), 3, 'my @r = |%h{$k}';
is runs({ $m.slipped('h') }), 2, '... of a Hash';
is runs({ $m.copied([1, 2]) }), '1z2', 'my @r = |@x copies';
is runs({ $m.key([1, 2.5, 3e0, 'é', True]) }), 'Int|1|Rat|5/2|Num|3|Str|é|Bool|1', '>>.WHICH.join';
is runs({ $m.key([]) }), '', '... of nothing';
is runs({ $m.key([Int, 1]) }), $m.key([Int, 1]), '... with a type object';
is-deeply runs({ $m.dims(R.new) }), True, 'a read-only accessor before a call';
is-deeply runs({ $m.rw(R.new) }), R.new.free == 3, 'an rw accessor hands out its container';

is runs({ $m.over-rows(5) }), 39, 'for over the rows a method answers';
is runs({ $m.over-row(5) }), '222', '... each in a scalar';
is runs({ $m.over-list(5) }), 9, '... over a List';
is runs({ $m.over-item(5) }), $m.over-item(5), '... over an Array in a scalar';
is $m.over-item(5), 2, '... which the call hands out as a list';
is runs({ $m.over-none(5) }), 0, '... over nothing';
is runs({ $m.over-range(5) }), 15, '... over a Range';
is runs({ $m.nested(5) }), 72, '... one in another';
is runs({ $m.stops(5) }), 4, '... left by a return';
is runs({ $m.alias([[1, 2], [3]]) }), 7, 'my @r = @rows shares the rows';
is runs({ $m.apart([[1, 2], [3]]) }), '22', '... but not the list of them';
is $m.rows.elems, 2, '... and the attribute has kept its size';

is runs({ $m.unsigned(5) }), 9, 'my UInt:D $x';
is runs({ $m.below(2) }), 2, '... which refuses a negative number';
is runs({ $m.down(0) }), 0, '... and a step below zero';
is runs({ $m.big(10 ** 18) }), 10 ** 19, '... and takes a big one';
is runs({ $m.junctions(1) }), 2, 'a loop over a Junction';
is-deeply runs({ $m.chain([[1, 2], [3, 4]], 2) }), True, '[&&] over a chain of conditions';
is-deeply runs({ $m.chain([[1, 2],], 2) }), False, '... with a false one in the middle';
is-deeply runs({ $m.chain([], 2) }), True, '... and an empty list first';
is runs({ $m.sums([1, 2.5, 3e0]) }), '6.5 7.5 3', 'OP= on typed variables';
is runs({ $m.sums([]) }), $m.sums([]), '... that never ran';
is runs({ $m.misfit([1, 2, 'x', 3.5, 4]) }), $m.misfit([1, 2, 'x', 3.5, 4]), '... whose type refuses the result';
is runs({ $m.visits([1, 2], 'a') }), '1-2 2-1 ', 'a loop over the rows of a method that declares a sub';
is runs({ $m.visits([3, 4], 'b') }), '3-4 4-3 ', '... for other arguments';
is runs({ $m.bumps(9) }), '3 1,2,9', 'its sub writes to the array it was passed';
is runs({ $m.holds(4) }), '4 5 8,2', '... and a scalar argument is a value';
is runs({ $m.shifted([1, 2]) }), '1 2 1 2', 'a block reads an omitted named argument';
is runs({ $m.shifted([1, 2], offset => 0.5e0) }), '1.5 2.5 1 2', '... a given one';
is runs({ $m.shifted(:by(3), [1, 2], :offset(1)) }), '2 3 3 6', '... and two, one before the list';
is runs({ $m.shift-sum([1, 2], :n(1), :n(5)) }), 13, '... the last of two of one name';
is runs({ $m.shift-sum(:n(2), [1, 2]) }), 7, '... a required one';

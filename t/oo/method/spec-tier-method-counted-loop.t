# `loop (my $i = 0; COND; $i++) { ... }` in a compiled body (ADR-22989): `next`
# goes to the step, and a body that stops inside the loop, in the condition, in
# the body or in the step, is continued by the frame from there.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

sub skip-one($v) { next if $v == 1; $v }
sub stop-at($v)  { last if $v == 2; $v }

class M {
    has $.calls is rw = 0;
    method sum($k)    { my $s = 0; loop (my $i = 0; $i < $k; $i++) { $s += $i }; $s }
    method pre($k)    { my $s = 0; loop (my $i = $k; $i > 0; --$i) { $s += $i }; $s }
    method by-two($k) { my $s = 0; loop (my $i = 0; $i < $k; $i += 2) { $s += $i }; $s }
    method nexts($k)  { my $s = 0; loop (my $i = 0; $i < $k; $i++) { next if $i == 2; $s += $i }; $s }
    method lasts($k)  { my $s = 0; loop (my $i = 0; $i < $k; $i++) { last if $i == 3; $s += $i }; $s }
    method after($k)  { loop (my $i = 0; $i < $k; $i++) { }; $i }
    method nested($k) {
        my $s = 0;
        loop (my $i = 0; $i < $k; $i++) {
            loop (my $j = 0; $j < $i; $j++) { next if $j == 1; $s += $i * $j + 1 }
        }
        $s
    }
    method around($k) {
        my $s = 0;
        for ^$k -> $a { loop (my $j = 0; $j < 3; $j++) { $s += $a * $j } }
        $s
    }
    method within($k) {
        my $s = 0;
        loop (my $i = 0; $i < 3; $i++) { for ^$k -> $a { next if $a == 1; $s += $a + $i } }
        $s
    }
    method while-in($k) {
        my $s = 0;
        loop (my $i = 0; $i < 3; $i++) { my $j = 0; while $j < $k { $j++; $s += $j } }
        $s
    }
    method elems(@a)   { my $s = 0; loop (my $i = 0; $i < @a.elems; $i++) { $s += @a[$i] }; $s }
    method text($k)    { my $s = ''; loop (my $i = 0; $i < $k; $i++) { $s ~= $i }; $s }
    method early($k)   { loop (my $i = 0; $i < 10; $i++) { return $i if $i * $i > $k }; -1 }
    method from($a, $b){ my $s = 0; loop (my $i = $a; $i < $b; $i++) { $s += 1 }; ($s, $i) }
    method limit       { $!calls++; 3 }
    method cond-call   { my $s = 0; loop (my $i = 0; $i < self.limit; $i++) { $s += $i }; $s }
    method kinds(@a)   { my $s = 0; loop (my $i = 0; $i < @a; $i++) { $s = $s + @a[$i] }; $s }
    method called-next($k) { my $s = 0; loop (my $i = 0; $i < $k; $i++) { $s += skip-one($i) }; $s }
    method called-last($k) { my $s = 0; loop (my $i = 0; $i < $k; $i++) { $s += stop-at($i) }; $s }
    method closures($k) { my @c; loop (my $i = 0; $i < $k; $i++) { my $v = $i; @c.push({ $v }) }; @c.map({ .() }).join(',') }
    method forever($k) { my $i = 0; loop { $i++; last if $i > $k }; $i }
    method no-cond($k) { my $s = 0; loop (my $i = 0; ; $i++) { last if $i > $k; $s += $i }; $s }
}

# Enough calls for the body to be compiled, then the last answer.
sub hot(&call) {
    my $r;
    $r = call() for ^1200;
    $r
}

my $m = M.new;
check hot({ $m.sum(4) }), 6, 'a counted loop';
check hot({ $m.sum(0) }), 0, 'that runs no iteration';
check hot({ $m.pre(4) }), 10, 'a prefix step down';
check hot({ $m.by-two(7) }), 12, 'a step of two';
check hot({ $m.nexts(5) }), 8, 'next runs the step';
check hot({ $m.lasts(9) }), 3, 'last does not';
check hot({ $m.after(5) }), 5, 'the variable after the loop';
check hot({ $m.nested(4) }), 10, 'nested counted loops with next';
check hot({ $m.around(3) }), 9, 'inside a for';
check hot({ $m.within(3) }), 12, 'around a for with next';
check hot({ $m.while-in(3) }), 18, 'around a while';
check hot({ $m.elems([1, 2, 3]) }), 6, 'over an array by index';
check hot({ $m.text(4) }), '0123', 'an appending body';
check hot({ $m.early(10) }), 4, 'return out of the loop';
check hot({ $m.from(1, 4) }), (3, 4), 'from a parameter';
check $m.from(0.5, 3), (3, 3.5), 'a Rat counter, whose step stops the body';
check $m.from(0e0, 2), (2, 2e0), 'a Num counter';

$m.calls = 0;
my $r = hot({ $m.cond-call });
check $r, 3, 'a call in the condition';
check $m.calls, 4 * 1200, 'made once an iteration and once more';

check hot({ $m.kinds([1, 2, 3]) }), 6, 'Ints';
check $m.kinds([1, 2.5, 3]), 6.5, 'a Rat in the middle';
check $m.kinds([1, 2 ** 70, 3]), 2 ** 70 + 4, 'a big Int in the middle stops the body';
check $m.kinds([1, '2', 3]), 6, 'and a string';
check hot({ $m.called-next(4) }), 5, 'next raised by a call runs the step';
check hot({ $m.called-last(5) }), 1, 'last raised by a call';
check hot({ $m.closures(3) }), '0,1,2', 'closures over a variable of the body';
check hot({ $m.forever(4) }), 5, 'loop with a block only';
check hot({ $m.no-cond(4) }), 10, 'loop without a condition';
check $m.sum(5000), 12497500, 'a long loop';
check $m.nested(60), (^60).map(-> $i { (^$i).grep(* != 1).map({ $i * $_ + 1 }).sum }).sum, 'long nested ones';

say "1..$n";
exit $failed ?? 1 !! 0;

use Test;

# A lazy `gather` suspends at a `take` in a routine, method or closure that its
# body called, and goes on from there at the next pull (#23779).

plan 30;

sub pull($seq, $n) {
    my $it := $seq.iterator;
    my @got;
    for ^$n {
        my $v := $it.pull-one;
        last if $v =:= IterationEnd;
        @got.push($v);
    }
    @got.join(' ')
}

# -- endless callees

sub count($n is copy) { loop { take $n++ } }
is pull((gather { count(3) }), 4), '3 4 5 6', 'an endless loop in a sub';

sub outer($n) { take 'o'; count($n) }
is pull((gather { outer(1) }), 4), 'o 1 2 3', 'two calls deep';

class C { has $.k; method m { my $n = $.k; while True { take $n++ } } }
is pull((gather { C.new(k => 5).m }), 3), '5 6 7', 'a method';

my &blk = -> $n is copy { loop { take $n++ } };
is pull((gather { blk(7) }), 3), '7 8 9', 'a closure';

sub down($n) { take $n; down($n + 1) }
is pull((gather { down(0) }), 5), '0 1 2 3 4', 'endless recursion';

is pull((gather { sub t($n is copy) { loop { take $n++ } }; t(10) }), 3),
    '10 11 12', 'a sub the gather body declares';

is pull((gather { my sub t($n) { take $n; t($n + 1) }; t(10) }), 3),
    '10 11 12', 'and a recursive one';

is pull((gather { sub t(\N) { for 1..3 -> \a { take $(a, a + N) } }; take .list[1] for gather t(10) }), 4),
    '11 12 13', 'a gather over a sub declared beside it';

# -- the callee runs only as far as it is pulled

{
    my @log;
    sub noisy { for 1..3 { @log.push("b$_"); take $_; @log.push("a$_") } }
    my $it := (gather { noisy() }).iterator;
    $it.pull-one;
    is @log.join(' '), 'b1', 'nothing after the first take has run';
    $it.pull-one;
    is @log.join(' '), 'b1 a1 b2', 'the second pull goes on after it';
}

# -- the frame comes back as it was

sub tree($t) { if $t ~~ List { tree($_) for $t.list } else { take $t } }
is pull((gather { tree((1, (2, (3, 4)), 5)) }), 9), '1 2 3 4 5', 'a recursive walk';

sub args($a, :$b = 9, *@r) { take $a; take $b; take $_ for @r }
is pull((gather { args(1, 2, 3, b => 4); args(5) }), 9), '1 4 2 3 5 9', 'parameters';

sub expr($n) { my $r = $n + (take 10); take $r }
is pull((gather { expr(1) }), 3), '10 11', 'a take in the middle of an expression';

sub anon { for ^3 { take ++$ } }
is pull((gather { anon() }), 4), '1 2 3', 'an anonymous state variable';

sub mapped { (1..3).map({ take $_ * 2 }).sink; take 'end' }
is pull((gather { mapped() }), 5), '2 4 6 end', 'a take in a block the callee maps';

sub tried { try { take 1; die 'x'; CATCH { default { take 2 } } }; take 3 }
is pull((gather { tried() }), 4), '1 2 3', 'a take in try and CATCH';

sub values { take 1; take 2; 42 }
is pull((gather { take 'r' ~ values() }), 4), '1 2 r42', 'the return value of the call';

{
    my $a := (gather { count(1) }).iterator;
    my $b := (gather { count(100) }).iterator;
    is ($a.pull-one, $b.pull-one, $a.pull-one, $b.pull-one).join(' '),
        '1 100 2 101', 'two gathers over one routine do not mix';
}

is (gather { count(1) })[^3].join(' '), '1 2 3', 'a slice of an endless gather';
is (gather { count(1) }).grep(* %% 5).head(2).join(' '), '5 10', 'and a lazy pipe';

# -- subs keep their variables over a suspension

is pull((gather { my $k = 5; sub t { $k++ }; for ^2 { take t() }; take t() }), 4),
    '5 6 7', 'a sub of the gather body';

sub inner-sub { my $k = 5; sub t { $k++ }; loop { take t() } }
is pull((gather { inner-sub() }), 3), '5 6 7', 'a sub of the callee';

is pull((gather { for ^2 -> $x { my $k = $x; sub t { $k++ }; take t(); take t() } }), 5),
    '0 1 1 2', 'a sub of a loop body';

is pull((gather { { my $z = 7; sub u { $z++ }; take u(); take u() }; take 1 }), 4),
    '7 8 1', 'a sub of a bare block';

sub shadow {
    my sub g { take 'in' }
    for ^2 { my sub g { take 'lo' }; g(); take 1 }
    g()
}
is pull((gather { shadow() }), 6), 'lo 1 lo 1 in', 'an inner sub ends with its loop';

# -- a `do` block with variables of its own

is pull((gather { do { my $k = 5; for ^3 { take $k++ } }; take 9 }), 5),
    '5 6 7 9', 'a do block goes on with its variables';

is pull((gather { my $r = 10 + do { my $q = 2; take $q; $q * 2 }; take $r }), 3),
    '2 14', 'and keeps the operands around it';

sub in-do { do { my $k = 5; sub t { $k++ }; loop { take t() } } }
is pull((gather { in-do() }), 3), '5 6 7', 'in a callee, with a sub';

{
    my $x = 1;
    is pull((gather { my $r = "a{ my $x = 5; take $x; $x++; $x }b"; take $r; take $x }), 4),
        '5 a6b 1', 'a block in a string';
}

{
    my $p = Promise.new;
    my $s = start { my $k = 3; sub t { $k++ }; t(); await $p; t() };
    $p.keep;
    is (await $s), 4, 'a sub over an await in a start block';
}

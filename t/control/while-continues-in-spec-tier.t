# A long loop of a routine that is called once goes on in a specialized body
# (#24087), from an iteration's boundary: what the frame's variables hold
# afterwards has to be what the frame's own loop leaves.  The TAP is written
# by hand, because `use Test` wraps the subs that are called here.

my int $n = 0;
my int $failed = 0;
sub check($got, $expected, $desc) {
    $n++;
    if $got eqv $expected {
        say "ok $n - $desc";
    }
    else {
        $failed++;
        say "not ok $n - $desc";
        say "# got $got.raku(), expected $expected.raku()";
    }
}

say '1..50';

sub letter(Str $c --> Bool:D) { my $o = $c.ord; 0x61 <= $o <= 0x7A }
sub same($x) { $x }

# --- the scanner of #24087: strings, a nested call and `last`
sub scan(Str:D $s) {
    my int $len = $s.chars;
    my sub at(Int:D $i) { $s.substr($i, 1) ~ $len }
    my int $end = 0;
    my $last;
    while $end < $len && $s.substr($end, 1) eq '<' {
        my $after = $s.substr($end + 1, 1);
        $last = $after;
        last if $after ne '' && letter($after);
        $end++;
    }
    [$end, $last, at(0)]
}
check scan('<' x 1000), [1000, '', '<1000'], 'to the end of the string';
check scan('<' x 1000 ~ 'b'), [999, 'b', '<1001'], 'last leaves the variables as they are';
check scan('<' x 1000 ~ '!'), [1000, '!', '<1001'], 'the condition ends it';
check scan('x'), [0, Any, 'x1'], 'no iteration at all';

# --- the kind of a value changes on the way
sub widens() {
    my $i = 0;
    my $x = 1;
    my $seen = '';
    while $i < 1000 {
        $x = 'text' if $i == 700;
        $x = 2.5 if $i == 800;
        $seen = $x if same($i) == 750;
        $i++;
    }
    [$i, $x, $seen]
}
check widens(), [1000, 2.5, 'text'], 'a variable changes its type';

# --- an Int that leaves 64 bits
sub grows() {
    my $i = 0;
    my $x = 1;
    while $i < 600 { $x = $x * 2 if same($i) >= 500; $i++ }
    [$i, $x]
}
check grows(), [600, 2 ** 100], 'a product leaves 64 bits';

# --- `my` of the same name in other blocks
sub shadows($k) {
    my $v = 'outer';
    if $k { my $v = 'inner'; same($v) }
    my $i = 0;
    while $i < 600 { my $v = same($i); $i = $v + 1 }
    [$v, $i]
}
check shadows(1), ['outer', 600], 'the outer variable of that name stays';

# --- a variable that a closure shares
sub shared() {
    my $count = 0;
    my &bump = { $count++ };
    my $i = 0;
    while $i < 600 { bump(); $i++ }
    [$count, $i]
}
check shared(), [600, 600], 'a callback counts in a captured variable';

sub read-by-callee() {
    my $i = 0;
    my $sum = 0;
    my sub add() { $sum += $i }
    while $i < 600 { add(); $i++ }
    [$sum, $i]
}
check read-by-callee(), [179700, 600], 'a nested sub reads the counter';

# --- an exception out of the loop
sub dies-at($i) { die 'stop' if $i == 700; $i }
sub caught() {
    my $i = 0;
    my $x = 0;
    try { while $i < 1000 { $i++; $x = dies-at($i) } }
    [$i, $x, $!.message]
}
check caught(), [700, 699, 'stop'], 'the variables after an exception';

# --- a take in a callee, pulled lazily
my $pulled = 0;
sub emits($i) { $pulled = $i; take $i }
sub endless() { my $i = 0; while $i >= 0 { $i++; emits($i) } }
my $lazy := gather { endless() };
check $lazy[400], 401, 'an element of an endless loop';
check $lazy[900], 901, 'a later one';
check $pulled < 5000, True, 'no more was run than about that';

# --- return and next/last from the body
sub returns() { my $i = 0; while True { $i++; return $i * 2 if same($i) == 800 } }
check returns(), 1600, 'return out of the loop';
sub skips() {
    my ($i, $odd) = 0, 0;
    while $i < 900 { $i++; next if same($i) %% 2; $odd++ }
    [$i, $odd]
}
check skips(), [900, 450], 'next';

# --- loop { }, and a loop in it
sub nested() {
    my $i = 0;
    my $inner = 0;
    loop {
        last if $i >= 600;
        my $j = 0;
        while $j < 3 { $inner += same($j); $j++ }
        $i++;
    }
    [$i, $inner]
}
check nested(), [600, 1800], 'a loop inside loop { }';

# --- the loop again, now compiled, with other kinds
sub again($s, $limit) {
    my $i = 0;
    my $t = $s;
    while $i < $limit { $t = same($t); $i++ }
    [$i, $t]
}
check (again('a', 600), again(1.5, 10), again(3, 600)), ([600, 'a'], [10, 1.5], [600, 3]), 'three runs';

# --- a readonly parameter
sub stores($p) { my $i = 0; while $i < 600 { $i++; try { $p = 1 } if same($i) == 500 }; [$i, $p] }
check stores(7), [600, 7], 'a parameter stays readonly';

# --- a typed variable refuses
sub typed() {
    my Int $x = 0;
    my $i = 0;
    try { while $i < 1000 { $i++; $x = same($i) == 700 ?? 'no' !! $i } }
    [$i, $x, $!.^name]
}
check typed(), [700, 699, 'X::TypeCheck::Assignment'], 'the constraint of a variable';

# --- variables that something else can reach
sub bound() { my $o = 0; my $x := $o; my $i = 0; while $i < 600 { $i++; $x = $x + same(1) }; [$o, $x] }
check bound(), [600, 600], 'a bound variable writes its source';

sub bound-inside() {
    my $a = 0; my $i = 0;
    while $i < 600 { my $r := $a; $r = $r + same(1); $i++ }
    $a;
}
check bound-inside(), 600, 'a binding made in the loop';

sub counts() { state $s = 0; my $i = 0; while $i < 600 { $i++; $s = $s + same(1) }; $s }
counts();
check counts(), 1200, 'a state variable';

our $o = 0;
sub reads-our() { $OUR::o }
sub ours() { my $i = 0; my $seen = 0; while $i < 600 { $i++; $o = $o + 1; $seen = reads-our() if $i == 500 }; [$o, $seen] }
check ours(), [600, 500], 'an our variable, read in the loop by a callee';

sub in-branch($flag) {
    my $r = 0;
    if $flag { my $e = 1; $r = same($e) + 1 }
    else { my int $e = 0; while $e < 700 { same($e); $e++ }; $r = $e }
    $r;
}
check [in-branch(False), in-branch(True), in-branch(False)], [700, 2, 700], 'one name in two branches';

sub by-name() { my $i = 0; my $sum = 0; while $i < 600 { $i++; $sum = $sum + same(1); $sum = EVAL('$sum + 1') if $i == 500 }; $sum }
check by-name(), 601, 'EVAL reads a variable of the loop';

# --- who else could read a variable while the loop runs
sub reads-closure() { my $i = 0; my $x = 0; my &r = { $x }; my $seen; while $i < 600 { $i++; $x = $x + same(1); $seen = r() if $i == 500 }; [$seen, $x] }
check reads-closure(), [500, 600], 'a closure called in the loop';
sub thread-reads() { my $i = 0; my $x = 0; my $seen; while $i < 600 { $i++; $x = $x + same(1); $seen = await start { $x } if $i == 500 }; [$seen, $x] }
check thread-reads(), [500, 600], 'a thread started in the loop';
sub thread-writes() { my $i = 0; my $x = 0; while $i < 600 { $i++; $x = $x + same(1); await start { $x = $x + 1000 } if $i == 500 }; $x }
check thread-writes(), 1600, 'a thread writes a variable of the loop';
sub topic() { $_ = 5; my $i = 0; my $s = 0; while $i < 600 { $i++; $s = $s + $_; $_ = same($i) if $i == 500 }; [$s, $_] }
check topic(), [500*5 + 100*500, 500], 'the topic';
sub dyn() { $*D }
sub dynamic() { my $*D = 0; my $i = 0; my $seen; while $i < 600 { $i++; $*D = same($i); $seen = dyn() if $i == 500 }; [$seen, $*D] }
check dynamic(), [500, 600], 'a dynamic variable read by a callee';
sub caller-my() { $CALLER::x }
sub framed() { my $i = 0; my $x is dynamic = 0; my $seen; while $i < 600 { $i++; $x = $x + same(1); $seen = caller-my() if $i == 500 }; [$seen, $x] }
check framed(), [500, 600], 'CALLER:: in a callee';
sub only-ref() { my $i = 0; my $a = [0]; while $i < 3000 { $i++; my $b = [$a[0] + same(1), 0]; $b[1] = $b if $i %% 7; $a = $b }; $a[0] }
check only-ref(), 3000, 'cyclic garbage while the run holds the only reference';
# --- when a variable is written back
sub leave-body() { my $i = 0; my $log = 0; while $i < 600 { $i++; LEAVE { $log = $log + $i }; same($i) }; $log }
check leave-body(), 180300, 'LEAVE in the body';
sub leave-block() { my $i = 0; my $seen; { LEAVE { $seen = $i }; while $i < 1000 { $i++; return [$i] if same($i) == 2000; last if $i == 700 } }; $seen }
check leave-block(), 700, 'LEAVE around the loop, after last';
my $g = 0;
sub leave-return() { my $i = 0; LEAVE { $g = $i }; while $i < 1000 { $i++; return $i if same($i) == 700 } }
check [leave-return(), $g], [700, 700], 'LEAVE of the routine, after return';
sub catches() { my $i = 0; my $seen = 0; { CATCH { default { $seen = $i } }; while $i < 1000 { $i++; die 'x' if same($i) == 700 } }; [$seen, $i] }
check catches(), [700, 700], 'CATCH around the loop';
sub undo() { my $i = 0; my $seen = 0; try { UNDO { $seen = $i }; while $i < 1000 { $i++; die 'x' if same($i) == 700 } }; $seen }
check undo(), 700, 'UNDO around the loop';
sub labels() { my $o = 0; my $i = 0; my $s = 0; OUT: while $o < 3 { $o++; $i = 0; while $i < 1000 { $i++; $s = $s + 1; next OUT if same($i) == 700 } }; [$o, $i, $s] }
check labels(), [3, 700, 2100], 'next of an outer loop';
# --- kinds and lines
sub kinds() { my $i = 0; my $x = 1; while $i < 1000 { $i++; $x = same($i) < 500 ?? $x + 1 !! $i == 500 ?? 2 ** 70 !! $i < 800 ?? $x + 1 !! $i == 800 ?? 'ab' !! $x }; $x }
check kinds(), 'ab', 'Int, a big Int, then a Str';
sub kinds2() { my $i = 0; my $x = 1; while $i < 900 { $i++; $x = $x + ($i == 600 ?? 0.5 !! same(1)) }; $x }
check kinds2(), 900.5, 'Int, then Rat';
sub lined() {
    my $i = 0;
    while $i < 1000 {
        $i++;
        die 'x' if same($i) == 700;
    }
}
sub line-of(&c) { try c(); $!.backtrace.list.grep({ .file.ends-with($*PROGRAM.basename) && .subname eq 'lined' })[0].line }
check line-of(&lined), 233, 'the line of the exception';

# --- types whose check looks at the value
sub int8-loop() { my int8 $x = 0; my $i = 0; while $i < 3000 { $i++; $x = $x + same(1) }; [$x] }
check int8-loop(), [-72], 'an int8 wraps';
sub byte-loop() { my byte $x = 0; my $i = 0; while $i < 3000 { $i++; same(1); $x++ }; [$x] }
check byte-loop(), [184], 'a byte wraps in ++';
sub num32-loop() { my num32 $x = 0e0; my $i = 0; while $i < 3000 { $i++; same(1); $x = $x + 0.1e0 }; [$x] }
check num32-loop(), [300.00909423828125e0], 'a num32 rounds each time';
sub uint-loop() { my UInt $x = 500; my $i = 0; while $i < 3000 { $i++; $x = $x - same(1) }; $x }
check (try uint-loop()), Nil, 'a UInt stops at 0';
sub uint-inner() { my $i = 0; my $s = 0; while $i < 900 { $i++; my UInt $x = 500 - same($i); $s++ }; $s }
check (try uint-inner()), Nil, 'a UInt declared in the body';
subset Small of Int where * < 1000;
sub small-loop() { my Small $x = 0; my $i = 0; while $i < 3000 { $i++; $x = $x + same(1) }; $x }
check (try small-loop()), Nil, 'a subset';
sub small-match() { my $i = 0; my $s = 0; while $i < 3000 { $i++; $s++ if same($i) ~~ Small }; $s }
check small-match(), 999, '~~ a subset';
sub uint-match() { my $i = 0; my $s = 0; while $i < 3000 { $i++; $s++ if same(700 - $i) ~~ UInt }; $s }
check uint-match(), 700, '~~ UInt';

# --- an array shared after a stop: the frame goes on with this iteration's `$b`
sub shares() { my $i = 0; my $a = [0]; while $i < 600 { $i++; my $b = [$a[0] + same(1), 0]; my $z = 1 if $i %% 7; $a = $b }; $a[0] }
check shares(), 600, 'an array shared by the frame after a stop';

exit $failed ?? 1 !! 0;

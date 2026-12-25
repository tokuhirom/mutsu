use Test;

# `use fatal` belongs to the unit, routine or package body it is written in, and covers all of it:
# what comes before it, and a `fail` of the program's own, which is called as `die`.
# Each row is a program and everything it prints, the errors' first line included.

my $mk = 'sub mk { Failure.new("z") }; ';

my @rows =
    # The program's own `fail` and `die`.
    ｢sub fail(*@a) { say "mine" }; try { fail("y"); 1 }; say $!.defined｣ => ｢True｣,
    ｢sub fail(*@a) { say "mine" }; try { fail "y"; 1 }; say $!.defined｣ => ｢True｣,
    ｢sub fail(*@a) { say "mine" }; try { fail; 1 }; say $!.defined｣ => ｢True｣,
    ｢sub fail(*@a) { say "mine" }; try { &fail("y"); 1 }; say $!.defined｣ => ｢mine False｣,
    ｢sub fail(*@a) { say "mine" }; sub g { fail("y"); 1 }; say g()｣ => ｢mine 1｣,
    ｢sub f { my &fail = { say "mine" }; use fatal; fail("y") }; f｣ => ｢y｣,
    ｢my &fail = { say "mine" }; { use fatal; fail("y") }｣ => ｢mine｣,
    ｢sub fail(*@a) { say "mine" }; use fatal; fail("y"); say 2｣ => ｢y｣,
    ｢sub fail(*@a) { say "mine" }; fail("y"); use fatal; say 2｣ => ｢y｣,
    ｢sub fail(*@a) { say "mine" }; use fatal; { fail("y") }; say 2｣ => ｢y｣,
    ｢sub fail(*@a) { say "mine" }; use fatal; no fatal; fail("y"); say 2｣ => ｢mine 2｣,
    ｢sub fail(*@a) { say "mine" }; EVAL 'use fatal; fail("y"); say 1'; say 2｣ => ｢y｣,
    ｢sub fail(*@a) { say "mine" }; use fatal; EVAL 'fail("y"); say 1'; say 2｣ => ｢mine 1 2｣,
    ｢class A { method fail($x) { say "m$x" } }; try { A.fail(1); 1 }; say $!.defined｣ => ｢m1 False｣,
    ｢sub die(*@a) { say "mydie @a[]" }; try { fail("y", 2); 1 }; say $!.defined｣ => ｢mydie y 2 False｣,
    ｢sub die(*@a) { say "mydie" }; sub fail(*@a) { say "mine" }; try { fail("y"); 1 }; say $!.defined｣ => ｢mydie False｣,
    # The scope.
    $mk ~ ｢my $x = mk(); say 1; use fatal; say 2｣ => ｢z｣,
    $mk ~ ｢{ my $x = mk(); say 1 }; use fatal; say 2｣ => ｢z｣,
    $mk ~ ｢use fatal; { no fatal; my $x = mk(); say 1 }; say 2｣ => ｢z｣,
    $mk ~ ｢use fatal; no fatal; my $x = mk(); say 1｣ => ｢1｣,
    $mk ~ ｢use fatal; my $x = mk(); no fatal; say 1｣ => ｢1｣,
    $mk ~ ｢no fatal; use fatal; my $x = mk(); say 1｣ => ｢z｣,
    $mk ~ ｢sub t { use fatal; no fatal; my $x = mk(); say 1 }; t｣ => ｢1｣,
    $mk ~ ｢sub t { no fatal; use fatal; my $x = mk(); say 1 }; t｣ => ｢z｣,
    $mk ~ ｢{ use fatal; no fatal; my $x = mk(); say 1 }｣ => ｢1｣,
    $mk ~ ｢module M { my $x = mk(); use fatal; say 1 }｣ => ｢z｣,
    $mk ~ ｢class M { my $x = mk(); use fatal; say 1 }｣ => ｢z｣,
    $mk ~ ｢class M { say 1; use fatal; method m { my $x = mk(); say 2 } }; M.m｣ => ｢1 z｣,
    $mk ~ ｢class M { method m { my $x = mk(); say 2 } }; M.m; use fatal;｣ => ｢z｣,
    $mk ~ ｢{ use fatal; class A { my $x = mk(); say 1 } }｣ => ｢z｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close).lines.grep(* !~~ /^ '  in ' | ^ $/).join(" "), .value, .key;
}

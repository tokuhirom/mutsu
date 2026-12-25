# Shapes for ADR-18034 D1 and D2 (t/control/loop-kernel-typed-decls.t): typed
# declarations and loop control in loop kernels. Each line is `name=answer`; the
# test runs the file with kernels on, with `MUTSU_KERNEL=off` and with
# `MUTSU_JIT=off`, and requires identical output.

sub died(&code) { try { code(); return 'lived' }; $!.^name }

# -- D1: declarations with an initializer --
{ my $s = 0; for 1..3000 -> $i { my Int $m = $i + 1; $s += $m }; say "Int=", $s }
{ my $s = 0; for 1..3000 -> $i { my int $m = $i + 1; $s += $m }; say "int=", $s }
{ my $s = 0; for 1..3000 -> $i { my int64 $m = $i * 2; $s += $m }; say "int64=", $s }
{ my $s = 0e0; for 1..3000 -> $i { my num $m = 1.5e0; $s = $s + $m }; say "num=", $s }
{ my $s = 0e0; for 1..3000 -> $i { my Num $m = $i.Num; $s = $s + $m }; say "Num=", $s }
{ my $s = 0; for 1..3000 -> $i { my int $b = $i > 7; $s += $b }; say "bool-into-int=", $s }
{ my $s = 0; for 1..3000 -> $i { my int $b; $b = $i > 7; $s += $b }; say "bool-assigned-int=", $s }
{ my $s = 0; for 1..300 -> $i { my Int $b = $i > 7; $s += 1 if $b === ($i > 7) }; say "bool-into-Int=", $s }
{ my $s = 0; for 1..3000 -> $i { my int8 $m = $i; $s += $m }; say "int8=", $s }
{ my $s = 0; for 1..3000 -> $i { my uint8 $m = $i; $s += $m }; say "uint8=", $s }
{ my $s = 0; for 1..80 -> $i { my Int $m = 2 ** 60 + $i; my Int $n = $m * 40; $s += $n }; say "big=", $s }
{ my $s = 0; for 1..80 -> $i { my int $m = 9223372036854775000; my int $k = $i * 100; $m = $m + $k; $s += $m }; say "int-wraps=", $s }

# -- D1: declarations without one --
{ my $s = 0; for 1..3000 -> $i { my int $m; $s += $m; $m = $i }; say "int-restarts=", $s }
{ my $s = 0e0; for 1..3000 -> $i { my num $m; $s = $s + $m; $m = 2e0 }; say "num-restarts=", $s }
{ my $s = 0; for 1..3000 -> $i { my Int $m; $m = $i; $s += $m }; say "Int-assigned=", $s }
{ my $s = 0; for 1..3000 -> $i { my Int $m; if $i %% 2 { $m = 1 } else { $m = 2 }; $s += $m }; say "Int-both=", $s }
{ my $s = 0; for 1..3000 -> $i { my Int $m; if $i %% 2 { $m = 1 }; $s += $m // 7 }; say "Int-one-branch=", $s }
{ my $n = 0; say "Int-one-branch-dies=", died({ for 1..3000 -> $i { my Int $m; if $i < 900 { $m = 1 }; $n = $n + $m } }), ",$n" }
{ my $n = 0; say "Int-unread=", died({ for 1..3000 -> $i { my Int $m; $n = $n + $m; $m = 1 } }), ",$n" }
{ my $s = 0; for 1..3000 -> $i { my Int $m; next if $i %% 3; $m = $i; $s += $m }; say "Int-next-before=", $s }
{ my $s = 0; for 1..3000 -> $i { my Int $m; for ^2 -> $j { $m = $j if $i > 9 }; $s += $m // 5 }; say "Int-in-nested=", $s }
{ my $s = 0; for 1..3000 -> $i { my Int $m; my $j = 0; while $j < $i % 2 { $m = 3; $j++ }; $s += $m // 5 }; say "Int-in-while=", $s }
{ my $s = 0e0; for 1..3000 -> $i { my Num $m; $m = 2e0; $s = $s + $m }; say "Num-assigned=", $s }
{ my $s = 0; for 1..300 -> $i { my $m; $s += 1 without $m; $m = $i }; say "untyped-restarts=", $s }

# -- D1: typed variables of the enclosing scope --
{ my Int $s = 0; for 1..3000 -> $i { $s += $i }; say "carried-Int=", $s, $s.VAR.of.^name }
{ my num $s = 0e0; for 1..3000 -> $i { $s = $s + 0.5e0 }; say "carried-num=", $s }
{ my Num $s = 0e0; for 1..3000 -> $i { $s = $s + 0.5e0 }; say "carried-Num=", $s }
{ my Int $s = 9223372036854775000; for 1..3000 -> $i { $s += $i }; say "carried-Int-big=", $s }
{ my Int $s = 0; my $e = died({ for 1..3000 -> $i { $s = $i == 2000 ?? 1e0 !! $i } }); say "carried-Int-bad=", $e, ",$s" }
{ my num32 $s = 0e0; for 1..300 -> $i { $s = $s + 0.1e0 }; say "carried-num32=", $s }

# -- D1: a value of the wrong kind, before, during and after a run --
{ my $k = 0; my $x = 1e0; say "bad-first=", died({ for 1..3000 -> $i { my Int $m = $x; $k = $i } }), ",$k" }
{ my $k = 0; my $x = 0; say "bad-later=", died({ for 1..3000 -> $i { $x = "s" if $i == 2500; my Int $m = $x; $k = $i } }), ",$k" }

# -- D1: loop parameters --
{ my $s = 0; for 1..3000 -> int $i { $s += $i }; say "param-int=", $s }
{ my $s = 0; for 1..3000 -> Int $i { $s += $i }; say "param-Int=", $s }
{ my $s = 0; for 1..50 -> Int $i { for 1..50 -> int $j { $s += $i * $j } }; say "param-nested=", $s }
{ my $k = 0; say "param-Str=", died({ for 1..3000 -> Str $i { $k++ } }), ",$k" }
{ my $s = 0; for (1, 2, 3) xx 200 -> ($a, $b, $c) { $s += $a }; say "param-destructured=", $s }

# -- D1: a user type named as a built-in one --
{
    my class Int { }
    my $k = 0;
    say "user-Int=", died({ for 1..3000 -> $i { my Int $m = $i; $k = $i } }), ",$k";
    say "user-Int-param=", died({ for 1..3000 -> Int $i { $k = $i } }), ",$k";
}
{ my subset Odd of Int where * !%% 2; my $k = 0; say "subset=", died({ for 1..3000 -> $i { my Odd $m = $i; $k = $i } }), ",$k" }

# -- D2: next and last --
{ my $s = 0; for 1..3000 -> $i { next if $i %% 7; $s += $i }; say "next=", $s }
{ my $s = 0; for 1..3000 -> $i { last if $i == 2000; $s += $i }; say "last=", $s }
{ my $s = 0; for 1..3000 -> $i { $s += $i; last if $i == 2000 }; say "last-after=", $s }
{ my $s = 0; for 1..3000 -> $i { $s += $i; last }; say "last-always=", $s }
{ my $i = 0; my $s = 0; while $i < 3000 { $i++; next if $i %% 3; last if $i > 2500; $s += $i }; say "while=", "$i,$s" }
{ my $i = 0; my $s = 0; until $i >= 3000 { $i++; next if $i %% 3; $s += $i }; say "until=", "$i,$s" }
{ my $s = 0; my $i; loop ($i = 0; $i < 3000; $i++) { next if $i %% 3; last if $i > 2500; $s += $i }; say "cstyle=", "$i,$s" }
{ my $s = 0; my $i = 0; loop { $i++; next if $i %% 3; last if $i > 2500; $s += $i }; say "loop=", "$i,$s" }
{ my $s = 0; my $i = 0; repeat { $i++; next if $i %% 3; last if $i > 2500; $s += $i } while $i < 3000; say "repeat=", "$i,$s" }

# Each kind of loop in each kind of loop, `next` and `last` in both.
{ my $s = 0; for ^90 -> $i { next if $i == 5; for ^40 -> $j { next if $j == 3; last if $j > $i; $s += $j }; last if $i == 80; $s += 1000 }; say "for-for=", $s }
{ my $s = 0; for ^90 -> $i { my $j = 0; while $j < 40 { $j++; next if $j == 3; last if $j > $i; $s += $j }; next if $i == 7; $s += 1000 }; say "for-while=", $s }
{ my $s = 0; for ^90 -> $i { loop (my $j = 0; $j < 40; $j++) { next if $j == 3; last if $j > $i; $s += $j }; next if $i == 7; $s += 1000 }; say "for-loop=", $s }
{ my $s = 0; for ^90 -> $i { my $j = 0; loop { $j++; last if $j > $i }; $s += $j }; say "for-bare=", $s }
{ my $s = 0; my $i = 0; while $i < 90 { $i++; next if $i == 5; for ^40 -> $j { last if $j > $i; $s += $j }; last if $i == 80 }; say "while-for=", "$i,$s" }
{ my $s = 0; my $i = 0; while $i < 90 { $i++; my $j = 0; while $j < 40 { $j++; next if $j == 3; last if $j > $i; $s += $j }; last if $i == 80 }; say "while-while=", "$i,$s" }
{ my $s = 0; loop (my $i = 0; $i < 90; $i++) { next if $i == 5; loop (my $j = 0; $j < 40; $j++) { next if $j == 3; last if $j > $i; $s += $j } }; say "loop-loop=", $s }
{ my $s = 0; loop (my $i = 0; $i < 90; $i++) { for ^40 -> $j { next if $j == 3; last if $j > $i; $s += $j }; last if $i == 80 }; say "loop-for=", $s }

# Loop control the kernel leaves to the generic path.
{ my $s = 0; ROWS: for ^90 -> $i { for ^40 -> $j { next ROWS if $j > $i; $s += $j }; $s += 1000 }; say "labelled=", $s }
{ my $s = 0; my $once = True; for ^300 -> $i { if $i == 200 && $once { $once = False; $s += 5; redo }; $s += $i }; say "redo=", $s }
{ my ($s, $n, $l) = 0, 0, 0; for ^300 -> $i { NEXT { $n++ }; LAST { $l += 10 }; next if $i %% 2; last if $i == 251; $s += $i }; say "phasers=", "$s,$n,$l" }
{ my @r = do for ^300 -> $i { next if $i %% 2; last if $i == 21; $i }; say "collected=", @r }

# The iteration that leaves early keeps its stores, once.
{ my @a = 0 xx 300; my $s = 0; for ^300 -> $i { @a[$i] = $i; next if $i %% 2; last if $i == 251; $s += $i }; say "stores=", @a.sum, ",$s" }
{ my @a; for ^300 -> $i { @a.push($i); last if $i == 251 }; say "pushes=", @a.elems }
{ my %h; my @k = <a b c d> xx 90; my $n = 0; for @k -> $k { %h{$k}++; $n++; last if $n == 301 }; say "counts=", %h.sort.map({ .key ~ .value }).join }
{ my $s = ''; for ^300 -> $i { next if $i %% 2; $s ~= 'x'; last if $i == 251 }; say "appends=", $s.chars }
{ my $p = 1; for ^300 -> $i { next if $i %% 2; $p = $p * 3; last if $i == 99 }; say "overflow-between=", $p }

# `!` and a constant condition.
{ my $s = 0; for ^3000 -> $i { if $i > 3 && !($i == 7) { $s += $i } }; say "not=", $s }
{ my $i = 0; while True { $i++; last unless $i < 2500 }; say "while-true=", $i }

# #12151's loop, shortened.
{
    my int $value = 0;
    for 1..20000 -> int $i {
        loop {
            my int $orig = $value;
            my int $new = $orig + $i;
            if $value == $orig { $value = $new; last }
        }
    }
    say "atomic-add=", $value;
}

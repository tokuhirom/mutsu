# Loops with a branch no loop kernel can run (ADR-18034 D4), which leave the
# kernel there and go back into it (D5). Run by
# t/control/loop-kernel-rare-branches.t.
use nqp;
my @log;
sub note-it($x) { @log.push("n$x"); $x }
sub out($name, *@v) { @log = (); say "$name=" ~ @v.join(',') }

# -- where the branch sits --
{ my $s = 0; for ^3000 -> $i { $s += $i; if $i % 700 == 699 { @log.push("i$i") } }; out 'for', $s, |@log }
{ my $s = 0; my $i = 0; while $i < 3000 { $s += $i; if $i % 700 == 699 { @log.push("i$i") }; $i++ }; out 'while', $s, $i, |@log }
{ my $s = 0; loop (my $i = 0; $i < 3000; $i++) { $s += $i; if $i % 700 == 699 { @log.push("i$i") } }; out 'cstyle', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 700 == 699 { @log.push("i$i") }; $s += $i }; out 'first', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 700 == 699 { @log.push("i$i") } else { $s += $i } }; out 'then', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 700 != 699 { $s += $i } else { @log.push("i$i") } }; out 'else', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 700 == 699 { @log.push("i$i") } elsif $i % 900 == 5 { @log.push("e$i") } else { $s += 1 } }; out 'elsif', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 100 < 50 { if $i % 1000 == 7 { @log.push("i$i") }; $s += 1 } ; $s += 2 }; out 'nested-if', $s, |@log }
{ my $s = 0; for ^3000 -> $i { next if $i % 5; if $i % 700 == 0 { @log.push("i$i"); next }; $s += $i }; out 'next', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i == 2100 { @log.push("end$i"); last }; $s += $i }; out 'last', $s, |@log }
{ my $s = 0; for ^3000 -> $i { $i % 700 == 699 && @log.push("i$i"); $s += $i }; out 'and', $s, |@log }
{ my $s = 0; for ^3000 -> $i { $i % 700 == 699 or $s += $i; }; out 'or', $s }
{ my $s = 0; for ^3000 -> $i { my $x = $i % 700 == 699 ?? note-it($i).chars !! 1; $s += $x }; out 'ternary', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 700 == 699 { my Str $t = "x$i"; @log.push($t) }; $s += $i }; out 'str-decl', $s, |@log }
{ my $s = 0; my $t = ''; for ^3000 -> $i { if $i % 700 == 699 { $t = $t ~ $i.Str.flip }; $s += $i }; out 'str-assign', $s, $t }
{ my $s = 0; for ^3000 -> $i { if $i % 1000 == 9 { for 1..3 -> $k { @log.push("k$k") } }; $s += $i }; out 'loop-in-branch', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 1000 == 9 { my $k = 3; while $k > 0 { @log.push("w$k"); $k-- } }; $s += $i }; out 'while-in-branch', $s, |@log }
{ my $s = 0; for ^3000 -> $i { if $i % 1000 == 9 { for 1..3 -> $k { @log.push("k$k") if $k == 2; $s++ } }; $s += $i }; out 'rarer-in-branch', $s, |@log }
{ my $s = 0; for ^60 -> $i { for ^60 -> $j { if $i * $j == 420 { @log.push("$i/$j") }; $s += $j } }; out 'inner', $s, |@log }
{ my $s = 0; for ^60 -> $i { my $j = 0; while $j < 60 { if $i * $j == 420 { @log.push("$i/$j") }; $s += $j; $j++ } }; out 'inner-while', $s, |@log }
{ my $s = 0; for ^300 -> $i { given $i % 100 { when 3 { @log.push("g$i") }; when 4 { $s += 4 }; default { $s += 1 } } }; out 'given', $s, |@log }
{ my $s = 0; for (1..2000).list -> $i { if $i % 700 == 0 { @log.push("i$i") }; $s += $i }; out 'list', $s, |@log }

# -- what the iteration had done before it left --
{ my @a; my %h; my $s = 0; for ^2000 -> $i { @a.push($i); %h{$i % 3}++; if $i % 300 == 299 { @log.push(@a.elems, %h.values.sum) }; $s += 1 }; out 'stores', $s, @a.elems, @a.sum, %h.values.sum, |@log }
{ my @a = 0 xx 10; my $s = 0; for ^2000 -> $i { @a[$i % 10] = $i; if $i % 300 == 299 { @log.push(@a.sum) }; $s += 1 }; out 'elems', $s, @a.sum, |@log }
{ my $t = ''; for ^2000 -> $i { $t ~= 'a'; if $i % 300 == 299 { @log.push($t.chars) } }; out 'append', $t.chars, |@log }
{ my $x = 0; for ^2000 -> $i { $x = $x + 1; my $y = $x * 2; if $i % 300 == 299 { @log.push($y, $x) }; $x = $x + $y - $y }; out 'vars', $x, |@log }
{ my $s = 0; my $p = 5; for ^2000 -> $i { if $i % 300 == 299 { $p = note-it($i) }; $s += $p }; out 'outer-var', $s, $p, |@log }
{ my $s = 0; my $e = (try { for ^3000 -> $i { $s += 1; if $i == 2500 { die "at $i" } }; 'no' }) // $!.message; out 'die', $s, $e }
{ my $p = 1; my $s = 0; for ^2000 -> $i { if $i == 900 { $p = 'str' }; $s += 1 if $p eq 'str' }; out 'kind-change', $s, $p }

# -- how often it leaves --
for 1, 2, 3, 15, 16, 17, 18, 100 -> $k {
    my $s = 0; my $n = 0;
    for ^2000 -> $i { $s += $i; if $i % $k == 0 { @log.push($i) ; $n++ } }
    out "every-$k", $s, $n, @log.elems, @log.sum;
    $s = 0; $n = 0; my $i = 0;
    while $i < 2000 { $s += $i; if $i % $k == 0 { @log.push($i) ; $n++ }; $i++ }
    out "every-while-$k", $s, $n, $i, @log.elems, @log.sum;
}
# A short loop started again and again.
{ my $s = 0; my @o = 'a' xx 300; for @o.kv -> $r, $v { for ^3 -> $i { $s += $i; if $i == 1 { @log.push("r$r") } } }; out 'restarted', $s, @log.elems, @log[*-1] }

# -- Unicode properties --
{
    my int $gc = nqp::unipropcode('General_Category');
    my int $want = nqp::unipvalcode($gc, 'Lu');
    my @ranges; my int $start = -1;
    loop (my int $point = 1; $point <= 0x600; $point++) {
        my int $matches = $point < 0x600 && !($point >= 0x100 && $point <= 0x120)
            && nqp::getuniprop_int($point, $gc) == $want;
        if $matches { $start = $point if $start == -1 }
        elsif $start != -1 { @ranges.push: (nqp::box_i($start, Int), nqp::box_i($point - 1, Int)).List; $start = -1 }
    }
    out 'uniprop', @ranges.elems, @ranges.map({ .[1] - .[0] + 1 }).sum, @ranges[0].join('-'), @ranges[*-1].join('-');
}

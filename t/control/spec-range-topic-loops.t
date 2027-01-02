# Loops over a range that read `$_` inside subs and methods, called often
# enough to run as compiled bodies. TAP is printed by hand: `use Test` keeps
# such loops out of them. The answers are rakudo's.
use NativeCall;
my %want;
sub id($x) { $x }
sub bump($x is rw) { $x = 99 }
my &outer = { $_ };
sub lp1(@i, $n) { my @r; @r[$_] = @i[$_] * 2 for ^$n; @r.join(",") }
sub lp2($n) { my $s = 0; for ^$n { $s += id($_) }; $s }
sub lp3($n) { my $s = ""; for 2..$n { $s ~= $_; $s ~= id($_ + 1) if $_ > 3 }; $s }
sub lp4(@i, $t) { my $a = CArray[$t].new; $a[$_] = @i[$_] for ^@i.elems; $a }
sub lp5($n) { my $s = 0; for ^$n { next if $_ %% 2; last if $_ > 7; $s += id($_) }; $s }
sub lp6($n) { $_ = "top"; my $s = ""; for ^$n { $s ~= id($_) }; $s ~ $_ }
sub lp7($n) { my $s = ""; for ^$n { for ^2 { $s ~= id($_) }; $s ~= id($_) }; $s }
sub lp8($n) { my @m; for ^$n { @m[$_][1] = id($_) }; @m.raku }
sub lp9($n) { my %h; for ^$n { %h{$_} = id($_); }; %h.sort.map({ .key ~ .value }).join(",") }
sub lp10($n) { my $s = ""; for ^$n { $s ~= outer($_) }; $s }
sub lp11($n) { my $r = ""; for ^$n { $r ~= (try { bump($_); "w" }) // "ro" }; $r }
sub lp12($n) { my $r = ""; for ^$n { $r ~= "$_;" ; $r ~= .Str; $r ~= $_.succ }; $r }
sub lp13(@i) { for ^@i { return $_ if id(@i[$_]) == 3 }; -1 }
sub lp14($n) { my $r = ""; for 1..$n { die "x$_" if id($_) == 3; $r ~= $_ }; $r }
sub lp15($n) { my @r; for ^$n { @r.push: $_; @r.push(id($_)) }; @r.join }
class C { has @.a; has $.t = 0; method m($n) { for ^$n { @!a[$_] = self.k($_); $!t += $_ }; @!a.join ~ $!t }; method k($x) { $x + 1 } }
{
    my $n = 0;
    for (q:to/END/).lines {
        4 0 2,4,6,8
        4 1 6
        4 2 2345
        4 3 4:1,2,3,4
        4 4 16
        4 5 0123top
        4 6 010011012013
        4 7 [[Any, 0], [Any, 1], [Any, 2], [Any, 3]]
        4 8 00,11,22,33
        4 9 0123
        4 10 rorororo
        4 11 0;011;122;233;34
        4 12 2
        4 13 x3
        4 14 00112233
        4 15 12346
        5 0 2,4,6,8,10
        5 1 10
        5 2 234556
        5 3 5:1,2,3,4,5
        5 4 16
        5 5 01234top
        5 6 010011012013014
        5 7 [[Any, 0], [Any, 1], [Any, 2], [Any, 3], [Any, 4]]
        5 8 00,11,22,33,44
        5 9 01234
        5 10 rororororo
        5 11 0;011;122;233;344;45
        5 12 2
        5 13 x3
        5 14 0011223344
        5 15 1234510
        6 0 2,4,6,8,10,12
        6 1 15
        6 2 23455667
        6 3 6:1,2,3,4,5,6
        6 4 16
        6 5 012345top
        6 6 010011012013014015
        6 7 [[Any, 0], [Any, 1], [Any, 2], [Any, 3], [Any, 4], [Any, 5]]
        6 8 00,11,22,33,44,55
        6 9 012345
        6 10 rorororororo
        6 11 0;011;122;233;344;455;56
        6 12 2
        6 13 x3
        6 14 001122334455
        6 15 12345615
        3 0 2,4,6
        3 1 3
        3 2 23
        3 3 3:1,2,3
        3 4 16
        3 5 012top
        3 6 010011012
        3 7 [[Any, 0], [Any, 1], [Any, 2]]
        3 8 00,11,22
        3 9 012
        3 10 rororo
        3 11 0;011;122;23
        3 12 2
        3 13 x3
        3 14 001122
        3 15 1233
        END
        my ($size, $k, $v) = .split(" ", 3);
        %want{$size}[$k] = $v;
    }
}
my @bad;
for 1..600 -> $i {
  my $n = 3 + $i % 4; my @i = (1..$n);
  my @l = lp1(@i, $n), lp2($n), lp3($n), (do { my $c = lp4(@i.map(*.Num).List, num64); $c.elems ~ ":" ~ (^$c.elems).map({ $c[$_] }).join(",") }),
    lp5($n * 3), lp6($n), lp7($n), lp8($n), lp9($n), lp10($n), lp11($n), lp12($n), lp13(@i), ((try lp14($n)) // $!.message), lp15($n), C.new.m($n);
  for @l.kv -> $k, $v { @bad[$k] //= "call $i: $v" if $v ne %want{$n}[$k] }
}
my @names = <element-store sum concat carray next-last outer-topic nested row hash code-variable rw-argument
  interpolation return die push method>;
say "1..{@names.elems}";
for @names.kv -> $k, $name {
  say @bad[$k] ?? "not ok {$k + 1} - $name" !! "ok {$k + 1} - $name";
  note "# @bad[$k]" if @bad[$k];
}
exit 1 if @bad.grep(*.defined);

use Test;

# `@y = ...` in a closure answers the array itself, and a Nil in the list
# becomes the default of that array.
plan 41;

is (do { my @o; my @y; my @r = (1..2).map({ @y = $_, $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..2).map({ (@y = $_, $_) }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my %y; my @r = (1..2).map({ %y = a=>$_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[\{a => 2} \{a => 2}]"｣;
is (do { my @o; my @y; my @r = (for 1..2 { @y = $_, $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = do for 1..2 { @y = $_, $_ }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..2).map({ @y = $_, $_; @y }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; sub f($n) { @y = $n, $n }; my @r = f(1), f(2); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r; @r.push(@y = 1,2); @r.push(@y = 3,4); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[3 4] [3 4]]"｣;
is (do { my @o; my @y; my @r = (@y = 1,2), (@y = 3,4); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[3 4] [3 4]]"｣;
is (do { my @o; my @y; my $a = (@y = 1,2); @y = 5; @o.push: ($a).gist; @o.join("|") }).raku,
    Q｢"[5]"｣;
is (do { my @o; my @y; my $a = (@y = 1,2); @y.push(5); @o.push: ($a).gist; @o.join("|") }).raku,
    Q｢"[1 2 5]"｣;
is (do { my @o; my @y; my @r = gather for 1..2 { take (@y = $_, $_) }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = [(@y = 1,2), 0]; @y = 9; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[9] 0]"｣;
is (do { my @o; my @y; my $l = ((@y = 1,2), 0); @y = 9; @o.push: ($l).gist; @o.join("|") }).raku,
    Q｢"([9] 0)"｣;
is (do { my @o; my @y; my $p = (a => (@y = 1,2)); @y = 9; @o.push: ($p).gist; @o.join("|") }).raku,
    Q｢"a => [9]"｣;
is (do { my @o; my @y; my %h = a => (@y = 1,2); @y = 9; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => [9]}"｣;
is (do { my @o; my @y; my @r = (1..2).map: { @y = $_, $_ if True }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..2).map({ if 1 { @y = $_, $_ } }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; class C19 { has @.a; method m($n) { @!a = $n, $n } }; my $o = C19.new; my @r = $o.m(1), $o.m(2); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..2).map(-> $n { @y = $n, $n }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..3).map({ @y = |@y, $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[1 2 3] [1 2 3] [1 2 3]]"｣;
is (do { my @o; my @y; my @r = [\+] 1..3; my @s = (1..2).map({ @y.push($_) }); @o.push: (@s).gist; @o.join("|") }).raku,
    Q｢"[[1 2] [1 2]]"｣;
is (do { my @o; my Int @y; my @r = (1..2).map({ @y = $_, $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[2 2] [2 2]]"｣;
is (do { my @o; my @y; my @r = (1..2).map({ @y[0] = $_, $_ }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[(1 1) (2 2)]"｣;
is (do { my @o; my %y; my @r = gather { take (%y = a=>1); take (%y = b=>2) }; @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[\{b => 2} \{b => 2}]"｣;
is (do { my @o; my @y; my $s = sub { state @z; @z = |@z, 1; }; my @r = (^3).map({ $s() }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[1 1 1] [1 1 1] [1 1 1]]"｣;
is (do { my @o; my @y is default(3); my $f = { @y = 1, Nil }; @o.push: ($f()).gist; @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 3]|[1 3]"｣;
is (do { my @o; my @y[2]; my $f = { @y = 1, 2 }; my $r = $f(); @y[0] = 7; @o.push: ($r).gist; @o.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @o; my @y; my $f = { (@y = 1, 2)[0] = 9 }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @y; my $f = { (@y = 1, 2).push(3) }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @y; my $f = { @y = @y, 1 }; $f(); @o.push: (@y.elems, @y[0] =:= @y).gist; @o.join("|") }).raku,
    Q｢"(2 False)"｣;
is (do { my @o; my %y; my $f = { (%y = a=>1)<b> = 2 }; $f(); @o.push: (%y.sort).gist; @o.join("|") }).raku,
    Q｢"(a => 1 b => 2)"｣;
is (do { my @o; my @y; my @r = (1..2).map({ @y .= push($_) }); @o.push: (@r).gist; @o.join("|") }).raku,
    Q｢"[[1 2] [1 2]]"｣;
is (do { my @o; my @y = 3,1,2; my @r = (1..2).map({ @y .= sort }); @o.push: (@r[0] =:= @r[1], @r).gist; @o.join("|") }).raku,
    Q｢"(False [[1 2 3] [1 2 3]])"｣;
is (do { my @o; my @y is default(3); my $f = { @y = 1, Nil; 1 }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 3]"｣;
is (do { my @o; my Int @y; my $f = { @y = 1, Nil; 1 }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 (Int)]"｣;
is (do { my @o; my Int @y; my $f = { @y = 1, Nil }; @o.push: ($f()).gist; @o.join("|") }).raku,
    Q｢"[1 (Int)]"｣;
is (do { my @o; my @y; my $f = { @y = 1, Nil; 1 }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 (Any)]"｣;
is (do { my @o; my @y; sub f { @y = 1, Nil }; f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[1 (Any)]"｣;
is (do { my @o; our @o43; sub f { @o43 = 1, Nil }; f(); @o.push: (@o43).gist; @o.join("|") }).raku,
    Q｢"[1 (Any)]"｣;
is (do { my @o; my @y := (1,2).Array; my $f = { @y = Nil, 1; 1 }; $f(); @o.push: (@y).gist; @o.join("|") }).raku,
    Q｢"[(Any) 1]"｣;

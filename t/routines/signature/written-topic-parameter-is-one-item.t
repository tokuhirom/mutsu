use Test;

# A `$_` that is written as a parameter, and the parameter of `given`, `if` and
# the loops, hold a list as one item (#24172).

plan 64;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; sub f($_) { my @a = $_; @o.push((@a.elems).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; -> $_ { my @a = $_; @o.push((@a.elems).gist) }([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { @o.push((($_,).raku).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"(\$[1, 2],)"｣;
is (e({ my @o; sub f($_) { @o.push(([$_].elems).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { @o.push(.gist) for $_ }; f([1,2]); @o.join("|") })).raku,
    Q｢"[1 2]"｣;
is (e({ my @o; sub f($_ is copy) { @o.push(.gist) for $_ }; f([1,2]); @o.join("|") })).raku,
    Q｢"[1 2]"｣;
is (e({ my @o; sub f($_) { @o.push(.gist) for $_ }; f({a=>1,b=>2}); @o.join("|") })).raku,
    Q｢"\{a => 1, b => 2}"｣;
is (e({ my @o; for ([1,2],) -> $_ { @o.push(.gist) for $_ }; given [1,2] -> $_ { @o.push(.gist) for $_ }; @o.join("|") })).raku,
    Q｢"[1 2]|[1 2]"｣;
is (e({ my @o; sub f($_ is raw) { @o.push(.gist) for $_ }; f([1,2]); @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; { @o.push(.gist) for $_ }([1,2]); @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; sub f($_) { @o.push(.gist) for .list; @o.push((.elems).gist); @o.push((.raku).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1|2|2|\$[1, 2]"｣;
is (e({ my @o; sub f($_) { @o.push(.raku) }; f((1,2)); f({a=>1}); f(1); f((1,2).Seq); @o.join("|") })).raku,
    Q｢"\$(1, 2)|\$\{:a(1)}|1|\$((1, 2).Seq)"｣;
is (e({ my @o; class A13 { method m($_) { @o.push([$_].elems) } }; A13.m([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; multi g(Array $_) { @o.push([$_].elems) }; multi g($_) { @o.push(("x").gist) }; g([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_ = [1,2]) { @o.push([$_].elems) }; f(); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f(:$_) { @o.push([$_].elems) }; f(:_([1,2])); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { given $_ { @o.push([$_].elems) } }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { for 1 { }; @o.push([$_].elems); { @o.push([$_].elems) }() }; f([1,2]); @o.join("|") })).raku,
    Q｢"1|1"｣;
is (e({ my @o; sub f($_) { when Array { @o.push([$_].elems) } }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { my @b = .map(* + 1); @o.push((@b).gist); my $x = $_; @o.push(($x.raku).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"[2 3]|\$[1, 2]"｣;
is (e({ my @o; sub f($_) { my &c = { [$_].elems }; @o.push((c()).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { my &c = -> { [$_].elems }; @o.push((c()).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; $_ = [1,2]; @o.push([$_].elems); @o.push(.gist) for $_; @o.join("|") })).raku,
    Q｢"1|[1 2]"｣;
is (e({ my @o; my @l = [1,2],[3,4]; for @l -> $_ { @o.push([$_].elems); .[0] = 9 }; @o.push((@l).gist); @o.join("|") })).raku,
    Q｢"1|1|[[9 2] [9 4]]"｣;
is (e({ my @o; my @l = [1,2],[3,4]; @o.push((@l.map(-> $_ { [$_].elems })).gist); @o.join("|") })).raku,
    Q｢"(1 1)"｣;
is (e({ my @o; my @l = [1,2],[3,4]; @o.push((@l.map({ [$_].elems })).gist); @o.join("|") })).raku,
    Q｢"(1 1)"｣;
is (e({ my @o; my @l = (1,2),(3,4); @o.push((@l.map(sub ($_) { [$_].elems })).gist); @o.push((@l.grep(-> $_ { [$_].elems == 1 }).elems).gist); @o.join("|") })).raku,
    Q｢"(1 1)|2"｣;
is (e({ my @o; sub f(@a, $_) { @o.push(($_ ~~ @a).gist); @o.push(($_.VAR.^name).gist) }; f([1,2],[1,2]); @o.join("|") })).raku,
    Q｢"True|Scalar"｣;
is (e({ my @o; sub f($_) { @o.push((.WHAT, .^name).gist); @o.push([+]($_)) }; f([1,2]); @o.join("|") })).raku,
    Q｢"((Array) Array)|2"｣;
is (e({ my @o; sub f($_) { g($_) }; sub g(*@a) { @o.push((@a.elems).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { g($_) }; sub g(+@a) { @o.push((@a.elems).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; sub f($_) { @o.push(($_ X 3).gist); @o.push((flat($_,4).elems).gist); @o.push((($_,4).flat.elems).gist) }; f([1,2]); @o.join("|") })).raku,
    Q｢"(([1 2] 3))|2|2"｣;
is (e({ my @o; my $f = -> $_, $y { [$_].elems ~ $y }; @o.push(($f([1,2],3)).gist); @o.join("|") })).raku,
    Q｢"13"｣;
is (e({ my @o; my $f = -> Array $_ { [$_].elems }; @o.push(($f([1,2])).gist); my &g = sub ($_) { return $_ }; @o.push((g([1,2]).raku).gist); @o.push(([g([1,2])].elems).gist); @o.join("|") })).raku,
    Q｢"1|\$[1, 2]|1"｣;
is (e({ my @o; with [1,2] -> $_ { @o.push([$_].elems) }; if [1,2] -> $_ { @o.push([$_].elems) }; @o.join("|") })).raku,
    Q｢"1|1"｣;
is (e({ my @o; sub f(($_, $b)) { @o.push([$_].elems) }; f(([1,2],3)); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; given [1,2] -> $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; given (1,2) -> $x { @o.push([$x].elems); @o.push(($x.raku).gist) }; @o.join("|") })).raku,
    Q｢"1|\$(1, 2)"｣;
is (e({ my @o; given {a=>1,b=>2} -> $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @a = 1,2; given @a -> $x { @o.push([$x].elems); @a.push(3); @o.push(($x.elems).gist) }; @o.join("|") })).raku,
    Q｢"1|3"｣;
is (e({ my @o; my $v = 1; given $v -> $x { $v = 2; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @a = 1,2; given @a[0] -> $x { @a[0] = 7; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; given [1,2] -> $x is raw { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; given [1,2] -> $x is copy { @o.push([$x].elems); $x = 4; @o.push(($x).gist) }; @o.join("|") })).raku,
    Q｢"1|4"｣;
is (e({ my @o; given [1,2] -> @x { @o.push([@x].elems) }; @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; with [1,2] -> $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; given [1,2] -> Array $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; given [1,2] -> Positional $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; given [1,2] -> $_ { @o.push([$_].elems); @o.push((.elems).gist); @o.push(.gist) for .list }; @o.join("|") })).raku,
    Q｢"1|2|1|2"｣;
is (e({ my @o; with (1,2) -> $_ { @o.push([$_].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; if (1,2) -> $_ { @o.push([$_].elems) }; if [1,2] -> $x { @o.push([$x].elems) }; @o.join("|") })).raku,
    Q｢"1|1"｣;
is (e({ my @o; if 0 { } elsif [1,2] -> $_ { @o.push([$_].elems) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; while [1,2] -> $_ { @o.push([$_].elems); last }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my $v = 1; given $v -> $_ { $v = 2; @o.push($_) }; @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my @a=1,2; given @a -> $_ { .push(3); @o.push([$_].elems) }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"1|[1 2 3]"｣;
is (e({ my @o; given [1,2] { @o.push([$_].elems) }; with [1,2] { @o.push([$_].elems) }; @o.join("|") })).raku,
    Q｢"2|2"｣;
is (e({ my @o; given (1,2).Seq -> $x { @o.push([$x].elems); @o.push(($x.elems).gist) }; @o.join("|") })).raku,
    Q｢"1|2"｣;
is (e({ my @o; given [1,2] -> $x { @o.push((($x,).raku).gist); my @a = $x; @o.push((@a.elems).gist); @o.push(.gist) for $x }; @o.join("|") })).raku,
    Q｢"(\$[1, 2],)|1|[1 2]"｣;
is (e({ my @o; given [1,2] -> ($a, $b) { @o.push(($a + $b).gist) }; @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; my @a = [1,2],[3,4]; for @a -> $_ { @o.push([$_].elems); .push(9) }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"1|1|[[1 2 9] [3 4 9]]"｣;
is (e({ my @o; my @a = [1,2],[3,4]; for @a <-> $_ { $_ = 5 }; @o.push((@a).gist); @o.join("|") })).raku,
    Q｢"[5 5]"｣;
is (e({ my @o; for (1,2),(3,4) -> $_ { @o.push(.gist) for $_ }; for (1,2),(3,4) -> $_, $b { @o.push(([$_].elems).gist) }; @o.join("|") })).raku,
    Q｢"(1 2)|(3 4)|1"｣;
is (e({ my @o; my $s = gather { take (1,2); take [3,4] }; for $s.list -> $_ { @o.push([$_].elems) }; @o.join("|") })).raku,
    Q｢"1|1"｣;
is (e({ my @o; for {a=>1},{b=>2} -> $_ { @o.push(.gist) for $_ }; @o.join("|") })).raku,
    Q｢"\{a => 1}|\{b => 2}"｣;

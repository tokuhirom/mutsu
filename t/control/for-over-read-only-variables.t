use Test;

# The topic of `for ($v,)` over a read-only `$v` is a value; a `.=` before a loop
# does not change what the loop writes to.
plan 32;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @log; sub f($v) { for ($v,) { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for $v { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for $v, 2 { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for ($v, $v) { $_ = 4 }; @log.push(($v).gist) }; f([1, 2]); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for ($v,) { $_++ }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @log; sub f($v) { for ($v,) -> $x is rw { $x = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @log; sub f($v) { ($v,).map({ $_ = 4 }).eager; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { my $l = ($v, 3); $l[0] = 4; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @log; sub f($v is copy) { for ($v,) { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f($v is rw) { for ($v,) { $_ = 4 }; @log.push(($v).gist) }; my $q = 1; f($q); @log.push(($q).gist); @log.join("|") })).raku,
    Q｢"4|4"｣;
is (e({ my @log; sub f(\v) { for (v,) { $_ = 4 }; @log.push((v).gist) }; my $q = 1; f($q); @log.push(($q).gist); @log.join("|") })).raku,
    Q｢"4|4"｣;
is (e({ my @log; sub f(\v) { for (v,) { $_ = 4 }; @log.push((v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; for 1, 2 -> $v { for ($v,) { $_ = 4 }; @log.push(($v).gist) }; @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; my $v := 5; for ($v,) { $_ = 4 }; @log.push(($v).gist); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for ($v,).list { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { given $v { $_ = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { $_ = 4 for $v; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for ($v => 1,) { .value = 4 }; @log.push(($v).gist) }; f(1); @log.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @log; sub f($v) { my \l = ($v,); l[0] = 4; @log.push(($v).gist) }; f([1]); @log.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @log; sub f($v) { for ($v,) { $_ = 4 }; @log.push(($v).gist) }; f([1]); @log.join("|") })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my @log; sub f($v) { for ($v,) { .push(4) }; @log.push(($v).gist) }; f([1]); @log.join("|") })).raku,
    Q｢"[1 4]"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= List; for [$v,] { $_ = 4; @log.push(.gist) } }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= elems; for [$v,] { $_ = 4; @log.push(.gist) } }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f($v) { my $x = $v; for [$v,] { $_ .= elems; @log.push(.gist) } }; f([1, 2]); @log.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @log; sub f($v) { for [$v,] { $_ .= List; @log.push(.gist) }; @log.push(($v).gist) }; f([1, 2]); @log.join("|") })).raku,
    Q｢"(1 2)|[1 2]"｣;
is (e({ my @log; sub f($v) { for [$v,] { $_ = 4; @log.push(.gist) }; @log.push(($v).gist) }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4|[1 2]"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= List; for [$v, 1] { $_ = 4; @log.push(.gist) }; @log.push(($x).gist) }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4|4|(1 2)"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= List; my @b = [$v,]; @b[0] = 5; @log.push((@b).gist); for @b { $_ = 6 }; @log.push((@b).gist) }; f([1, 2]); @log.join("|") })).raku,
    Q｢"[5]|[6]"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= Array; for [$v,] { $_ = 4; @log.push(.gist) } }; f((1, 2)); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= Str; for [$v,] { $_ = 4; @log.push(.gist) } }; f(5); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f(@v) { my $x = @v; $x .= List; for [@v,] { $_ = 4; @log.push(.gist) } }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; sub f($v) { my $x = $v; $x .= List; for [$v,] -> $y is rw { $y = 4; @log.push(($y).gist) } }; f([1, 2]); @log.join("|") })).raku,
    Q｢"4"｣;

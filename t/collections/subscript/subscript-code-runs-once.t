use Test;

# The code object in `@a[-> $n { ... }]` runs once, wherever the subscript stands,
# and what it throws propagates.
plan 23;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @log; my @a = 1, 2, 3; my $c = 0; my &f = { @a[-> $n { $c++; die "boom" }] }; try f(); @log.push(($c, $!.message).gist); @log.join("|") })).raku,
    Q｢"(1 boom)"｣;
is (e({ my @log; my @a = 1, 2, 3; my $c = 0; my &f = { @a[-> $n { $c++; $n - 1 }] }; f() = 9; @log.push(($c, @a).gist); @log.join("|") })).raku,
    Q｢"(1 [1 2 9])"｣;
is (e({ my @log; my @a = 1, 2, 3; my $c = 0; my &f = { @a[-> $n { $c++; 0, 1 }] }; f()[0] = 9; @log.push(($c, @a).gist); @log.join("|") })).raku,
    Q｢"(1 [9 2 3])"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[0..*-2] }; @log.push((f()).gist); f() = 7, 8; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(1 2)|[7 8 3]"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[*-9] }; @log.push(((try f()).defined).gist); @log.push(($!.^name).gist); @log.push((f().^name).gist); @log.join("|") })).raku,
    Q｢"False|X::OutOfRange|Failure"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[*+2] }; @log.push((f()).gist); f() = 5; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(Any)|[1 2 3 (Any) (Any) 5]"｣;
is (e({ my @log; my @a = 1, 2, 3; my $c = 0; my $x := @a[-> $n { $c++; $n - 1 }]; $x = 9; @log.push(($c, @a).gist); @log.join("|") })).raku,
    Q｢"(1 [1 2 9])"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[* / 2] }; @log.push((f()).gist); f() = 9; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"2|[1 9 3]"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[{ "1" }] }; @log.push((f()).gist); @log.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[*-1, *-2] }; @log.push((f()).gist); f()[0] = 9; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(3 2)|[1 2 9]"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[^*] }; @log.push((f()).gist); @log.join("|") })).raku,
    Q｢"(1 2 3)"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[1..*] }; @log.push((f()).gist); f()[0] = 7; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(2 3)|[1 7 3]"｣;
is (e({ my @log; my @a = [1, 2], [3, 4]; my &f = { @a[*-1][*-1] }; @log.push((f()).gist); f() = 9; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"4|[[1 2] [3 9]]"｣;
is (e({ my @log; my @a; my $i = 3; my &f = { @a[$i % *] }; try f(); @log.push(($!.^name).gist); @log.join("|") })).raku,
    Q｢"X::Numeric::DivideByZero"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[{ * }] }; @log.push((f().^name).gist); @log.join("|") })).raku,
    Q｢"List"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[-> $n { Any }] }; try f(); @log.push(($!.defined).gist); @log.join("|") })).raku,
    Q｢"True"｣;
is (e({ my @log; my @a = 1..*; my &f = { @a[*-1] }; try f(); @log.push(($!.^name).gist); @log.join("|") })).raku,
    Q｢"X::Cannot::Lazy"｣;
is (e({ my @log; my @a = 1, 2, 3; sub g(\x) { x = 5 }; g(@a[*-1]); @log.push((@a).gist); g(@a[*]); @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 2 5]|[5 (Any) (Any)]"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[-> $n { () }] }; @log.push((f()).gist); @log.join("|") })).raku,
    Q｢"()"｣;
is (e({ my @log; my @a = 1, 2, 3; for @a[*-2..*-1] { $_ = 0 }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 0 0]"｣;
is (e({ my @log; my @a = 1, 2, 3; for @a[{ 0, 2 }] { $_ = 0 }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[0 2 0]"｣;
is (e({ my @log; my @a = 1, 2, 3; my &f = { @a[*-1]:exists }; @log.push((f()).gist); my &g = { @a[*-1]:p }; @log.push((g()).gist); @log.join("|") })).raku,
    Q｢"True|2 => 3"｣;
is (e({ my @log; my $s = (1, 2, 3); my &f = { $s[*-1] }; @log.push((f()).gist); try { f() = 3 }; @log.push(($!.^name).gist); @log.join("|") })).raku,
    Q｢"3|X::Assignment::RO"｣;

use Test;

# `given` / `with` / `if` bind `$_` and a writable parameter to the container their
# topic names: a lexical, an attribute, an element.
plan 182;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (do { class A1 { has $!a = 1; method m { given $!a { $_++ }; $!a } }; A1.new.m }).raku,
    Q｢2｣;
is (do { class A2 { has $!a = 1; method m { with $!a { $_++ }; $!a } }; A2.new.m }).raku,
    Q｢2｣;
is (do { class A3 { has $!a = 1; method m { $_++ given $!a; $!a } }; A3.new.m }).raku,
    Q｢2｣;
is (do { class A4 { has $!a = 1; method m { $_++ with $!a; $!a } }; A4.new.m }).raku,
    Q｢2｣;
is (do { class A5 { has $!a = 1; method m { $_++ for $!a; $!a } }; A5.new.m }).raku,
    Q｢2｣;
is (do { class A6 { has $!a = 1; method m { given $!a -> $x is rw { $x++ }; $!a } }; A6.new.m }).raku,
    Q｢2｣;
is (do { class A7 { has $!a = 1; method m { if $!a -> $x is rw { $x++ }; $!a } }; A7.new.m }).raku,
    Q｢2｣;
is (do { class A8 { has $.a is rw = 1; method m { given $.a { $_++ }; $!a } }; A8.new.m }).raku,
    Q｢2｣;
is (do { class A9 { has $!a = 1; method m { s/1/7/ with $!a; $!a } }; A9.new.m }).raku,
    Q｢"7"｣;
is (do { class A10 { has $!a = "b"; method m { given $!a { s/b/c/ }; $!a } }; A10.new.m }).raku,
    Q｢"c"｣;
is (do { class A11 { has $!a = "b"; method m { given $!a { .=uc }; $!a } }; A11.new.m }).raku,
    Q｢"B"｣;
is (do { class A12 { has $!a = "b"; method m { given $!a { $_ = 4 }; $!a } }; A12.new.m }).raku,
    Q｢4｣;
is (do { class A13 { has $!a = "b"; method m { given $!a { when "b" { $_ = 4 } }; $!a } }; A13.new.m }).raku,
    Q｢4｣;
is (do { class A14 { has $!a = "b"; method m { given $!a { my $c = { $_ = 5 }; $c() }; $!a } }; A14.new.m }).raku,
    Q｢5｣;
is (do { class A15 { has @!a = 1,2; method m { given @!a[0] { $_ = 5 }; @!a.raku } }; A15.new.m }).raku,
    Q｢"[5, 2]"｣;
is (do { class A16 { has $!a = "b"; method m { given $!a { $!a = 3; $_ } } }; A16.new.m }).raku,
    Q｢3｣;
is (do { class A17 { has $!a; method m { without $!a { $_ = 5 }; $!a } }; A17.new.m }).raku,
    Q｢5｣;
is (do { class A18 { has $.a = 1; method m { given $.a { $_ = 5 }; $!a } }; A18.new.m }).raku,
    Q｢1｣;
is (do { class A19 { has $.a is rw = 1; method m { given $.a { $_ = 5 }; $!a } }; A19.new.m }).raku,
    Q｢5｣;
is (do { class A20 { has $.a is rw = 1; method m { with $.a { $_ = 5 }; $!a } }; A20.new.m }).raku,
    Q｢5｣;
is (do { class A21 { has $!a = [1,2]; method m { given $!a { $_ = 5 }; $!a } }; A21.new.m }).raku,
    Q｢5｣;
is (do { class A22 { has $!a = [1,2]; method m { given $!a { $_ = 5; $!a = 6; $_ } } }; A22.new.m }).raku,
    Q｢6｣;
is (do { class A23 { has $!a = [1,2]; method m { given $!a { .push(3) }; $!a } }; A23.new.m }).raku,
    Q｢$[1, 2, 3]｣;
is (do { class A24 { has $!a = "b"; method m { given $!a { self.c; $_ } }; method c { $!a = 9 } }; A24.new.m }).raku,
    Q｢9｣;
is (do { class A25 { has $!a = "b"; method m { with $!a { self.c; $_ } }; method c { $!a = 9 } }; A25.new.m }).raku,
    Q｢9｣;
is (do { class A26 { has $!a = "b"; method m { my @r = do given $!a { self.c; $_ }; @r } ; method c { $!a = 9 } }; A26.new.m }).raku,
    Q｢[9]｣;
is (do { class A27 { has $!a = "b"; method m { given $!a { when "b" { self.c; $_ } } }; method c { $!a = 9 } }; A27.new.m }).raku,
    Q｢9｣;
is (do { class A28 { has $!a = "b"; method m { given $!a { when "b" { self.c; proceed }; when 9 { "nine" } } }; method c { $!a = 9 } }; A28.new.m }).raku,
    Q｢"nine"｣;
is (do { class A29 { has $!a = "b"; method m { given $!a { my @l = lazy gather { take $_ }; $!a = 7; @l[0] } } }; A29.new.m }).raku,
    Q｢7｣;
is (do { class A30 { has $!a = "b"; method m { given $!a { my $s = { $_ }; $!a = 7; $s() } } }; A30.new.m }).raku,
    Q｢7｣;
is (do { class A31 { has $!a = "b"; method m { my $s = do given $!a { -> { $_ } }; $!a = 7; $s() } }; A31.new.m }).raku,
    Q｢7｣;
is (do { role R32 { has $!a = 1; method m { given $!a { $_++ }; $!a } }; class A32 does R32 {}; A32.new.m }).raku,
    Q｢2｣;
is (do { role R33 { has $!a = 1; method m { given $!a { $_++ }; $!a } }; (5 but R33).m }).raku,
    Q｢2｣;
is (do { class A34 { has $!a = 1; method m { sub f { given $!a { $_++ } }; f; $!a } }; A34.new.m }).raku,
    Q｢2｣;
is (do { class A35 { has $!a = 1; method m { { given $!a { $_++ } }(); $!a } }; A35.new.m }).raku,
    Q｢2｣;
is (do { class A36 { has $!a = 1; method m { (^3).map({ $_++ given $!a }).eager; $!a } }; A36.new.m }).raku,
    Q｢4｣;
is (do { class A37 { has $!a is default(4); method m { given $!a { $_ = Nil }; $!a } }; A37.new.m }).raku,
    Q｢4｣;
is (do { class A38 { has Int $!a; method m { given $!a { $_ = 3; $_++ }; $!a } }; A38.new.m }).raku,
    Q｢4｣;
is (do { class A39 { has $!a; method m { given $!a { $_<x> = 3 }; $!a } }; A39.new.m }).raku,
    Q｢${:x(3)}｣;
is (do { class A40 { has $!a; method m { given $!a { .<x> = 3; .<y>++ }; $!a } }; A40.new.m }).raku,
    Q｢${:x(3), :y(1)}｣;
is (do { class A41 { has $!a = 1; method m { given $!a { $_ := 5 }; $!a } }; A41.new.m }).raku,
    Q｢1｣;
is (do { class A42 { has $!a = 1; method m { given $!a <-> $x { $x = 8 }; $!a } }; A42.new.m }).raku,
    Q｢8｣;
is (do { class A43 { has $!a = 1; method m { given $!a -> $x is copy { $x = 8 }; $!a } }; A43.new.m }).raku,
    Q｢1｣;
is (do { class A44 { has $!a = 1; method m { with $!a -> $x is rw { $x = 8 }; $!a } }; A44.new.m }).raku,
    Q｢8｣;
is (do { class A45 { has $!a = 1; method m { given $!a { f($_) }; $!a }; sub f($x is rw) { $x = 6 } }; A45.new.m }).raku,
    Q｢6｣;
is (do { class A46 { has $!a = "a"; method m { given $!a { tr/a/b/ }; $!a } }; A46.new.m }).raku,
    Q｢"b"｣;
is (do { class A47 { has $!a = 1; method m { given $!a { $_ += 4; $_ ~= "x" }; $!a } }; A47.new.m }).raku,
    Q｢"5x"｣;
is (do { class A48 { has $!a = 1; method m { given $!a { given $_ { $_++ } }; $!a } }; A48.new.m }).raku,
    Q｢2｣;
is (do { class A49 { has $!a = 1; method m { given $!a // 2 { $_ = 5 }; $!a } }; A49.new.m }).raku,
    Q｢5｣;
is (do { class A50 { has $!a = 1; method m { given ($!a) { $_ = 5 }; $!a } }; A50.new.m }).raku,
    Q｢5｣;
is (do { class A51 { has $!a = 1; method m { given $!a = 4 { $_ = 5 }; $!a } }; A51.new.m }).raku,
    Q｢5｣;
is (do { class A52 { has int $!a = 1; method m { given $!a { $_ = 5 }; $!a } }; A52.new.m }).raku,
    Q｢5｣;
is (do { class A53 { has $!a = 1; method m { $_ = 7 given $!a; $!a } }; A53.new.m }).raku,
    Q｢7｣;
is (do { class A54 { has $!a = 1; method m { $_ = 7 if .defined given $!a; $!a } }; A54.new.m }).raku,
    Q｢7｣;
is (do { class A55 { has $!a = 1; method m { given self!r { $_ = 7 }; $!a }; method !r is rw { $!a } }; A55.new.m }).raku,
    Q｢7｣;
is (do { class A56 { has $!a = 1; method m { given $!a.VAR { .^name } } }; A56.new.m }).raku,
    Q｢"Scalar"｣;
is (do { class A57 { has $!a = 1; submethod TWEAK { given $!a { $_++ } }; method m { $!a } }; A57.new.m }).raku,
    Q｢2｣;
is (do { class A58 { has $.a is rw = 1; method m { my $r = do given $.a { $_ = 5; 1 }; $!a } }; A58.new.m }).raku,
    Q｢5｣;
is (do { class A59 { has @!a = 1,2; method m { given @!a { .push(5) }; @!a } }; A59.new.m }).raku,
    Q｢[1, 2, 5]｣;
is (do { class A60 { has $!a = 1; method m { with $!b { } orwith $!a { $_++ }; $!a }; has $!b }; A60.new.m }).raku,
    Q｢2｣;
is (do { my $x = 1; my @r; given $x -> $v is rw { $v = 3; @r.push: $x; $x = 9; @r.push: $v }; @r.push: $x; @r }).raku,
    Q｢[3, 9, 9]｣;
is (do { my $x = 1; my @r; given $x -> $v { $x = 9; @r.push: $v }; @r }).raku,
    Q｢[1]｣;
is (do { my $x = 1; my @r; with $x -> $v is rw { $v = 3; @r.push: $x; $x = 9; @r.push: $v }; @r.push: $x; @r }).raku,
    Q｢[3, 9, 9]｣;
is (do { my $x = 1; my @r; with $x -> $v { $x = 9; @r.push: $v }; @r }).raku,
    Q｢[1]｣;
is (do { my $x = 1; given $x <-> $v { $v++ }; $x }).raku,
    Q｢2｣;
is (do { my $x = 1; my $s; given $x -> $v is rw { $s = { $v++ } }; $s(); $s(); $x }).raku,
    Q｢3｣;
is (do { my Int $x = 1; try given $x -> $v is rw { $v = "a"; }; ($x, $!.^name) }).raku,
    Q｢(1, "X::TypeCheck::Assignment")｣;
is (do { my Int $x = 1; given $x -> $v is rw { try $v = "a"; }; ($x, $!.^name) }).raku,
    Q｢(1, "X::TypeCheck::Assignment")｣;
is (do { my $x = 1; given $x -> Int $v is rw { try $v = "a"; }; $x }).raku,
    Q｢"a"｣;
is (do { my @a = 1,2; my @r; given @a[0] -> $v is rw { $v = 3; @r.push: @a[0]; @a[0] = 9; @r.push: $v }; @r }).raku,
    Q｢[3, 9]｣;
is (do { my %a = a=>1; my @r; given %a<a> -> $v is rw { $v = 3; @r.push: %a<a>; %a<a> = 9; @r.push: $v }; @r }).raku,
    Q｢[3, 9]｣;
is (do { my %a; given %a<a> -> $v is rw { $v = 3 }; %a }).raku,
    Q｢{:a(3)}｣;
is (do { my %a; given %a<a><b> -> $v is rw { $v = 3 }; %a }).raku,
    Q｢{:a(${:b(3)})}｣;
is (do { class A74 { has $.a is rw = 1 }; my $o = A74.new; my @r; given $o.a -> $v is rw { $v = 3; @r.push: $o.a }; @r }).raku,
    Q｢[3]｣;
is (do { my $x = 1; given $x -> $v is rw { $v := 5 }; $x }).raku,
    Q｢1｣;
is (do { my $x = 1; my @r; given $x -> $v is rw { $x := 5; @r.push: $v; $v = 7 }; @r.push: $x; @r }).raku,
    Q｢[1, 5]｣;
is (do { my @a = 1,2; given @a -> @v { @v.push: 3 }; @a }).raku,
    Q｢[1, 2, 3]｣;
is (do { my @a = 1,2; given @a -> $v { $v.push: 3 }; @a }).raku,
    Q｢[1, 2, 3]｣;
is (do { my $x = 1; my $n; given $x -> $v is rw { $n = $v.VAR.name }; $n }).raku,
    Q｢"\$x"｣;
is (do { my $x = 1; given $x -> $v is rw { given $v -> $w is rw { $w = 8 } }; $x }).raku,
    Q｢8｣;
is (do { my $x = 1; sub f($y is rw) { $y = 6 }; given $x -> $v is rw { f($v) }; $x }).raku,
    Q｢6｣;
is (do { my $x = 1; if $x -> $v is rw { $v = 3 }; $x }).raku,
    Q｢3｣;
is (do { my $x = 1; my @r; if $x -> $v is rw { $v = 3; @r.push: $x; $x = 9; @r.push: $v }; @r }).raku,
    Q｢[3, 9]｣;
is (do { my @a = 1,2; my @r; if @a[0] -> $v is rw { $v = 3; @r.push: @a[0] }; @r }).raku,
    Q｢[3]｣;
is (do { my $x = 1; my $r = do given $x -> $v is rw { $v = 3; $x }; $r }).raku,
    Q｢3｣;
is (do { my $x = 1; my @r = do given $x -> $v is rw { $v = 3; $x }; @r }).raku,
    Q｢[3]｣;
is (do { my $x = [1,2]; given $x -> $v is rw { $v = 3 }; $x }).raku,
    Q｢3｣;
is (do { my $x = [1,2]; given $x -> @v { @v.push: 3 }; $x }).raku,
    Q｢$[1, 2, 3]｣;
is (do { my $x = 1; for ^2 { given $x -> $v is rw { $v++ } }; $x }).raku,
    Q｢3｣;
is (do { my $x; without $x -> $v is rw { $v = 3 }; $x }).raku,
    Q｢3｣;
is (do { my $x = "ab"; given $x -> $v is rw { $v ~~ s/a/b/ }; $x }).raku,
    Q｢"bb"｣;
is (do { my $x = 1; sub f { given $x -> $v is rw { $v = 3; $x } }; f() }).raku,
    Q｢3｣;
is (do { sub f($p is rw) { given $p -> $v is rw { $v = 3; $p } }; my $x = 1; f($x) + $x }).raku,
    Q｢6｣;
is (do { my $x = 1; while $x -> $v is rw { $v = 0 }; $x }).raku,
    Q｢0｣;
is (do { my $x = 0; unless $x -> $v { $x = 4; $v } }).raku,
    Q｢0｣;
is (do { my $x = 1; my $y = 2; given $x // $y -> $v is rw { $v = 3 }; $x }).raku,
    Q｢3｣;
is (do { my \x = my $ = 4; given x -> $v is rw { $v = 3 }; x }).raku,
    Q｢3｣;
is (e({ my $x = 1; my $r = do given $x -> $v is rw { $v = 3 }; $x })).raku,
    Q｢3｣;
is (e({ given 5 -> $v is rw { 1 } })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my $r = do given 5 -> $v is rw { 1 }; $r })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ with 5 -> $v is rw { 1 } })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @a = 1,2; given @a -> $v is rw { 1 } })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @a = 1,2; with @a -> $v is rw { 1 } })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @a = 1,2; given @a.head -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[9, 2]｣;
is (e({ my @a = 1,2; with @a.head -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[9, 2]｣;
is (e({ my @a = 1,2; given @a.first -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[9, 2]｣;
is (e({ my $x = 1; given ($x = 5) -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ given (my $x = 5) -> $v is rw { $v = 9; $x } })).raku,
    Q｢9｣;
is (e({ given my $x = 5 -> $v is rw { $v = 9; $x } })).raku,
    Q｢9｣;
is (e({ my $z = 1; sub f is rw { $z }; given f() -> $v is rw { $v = 9 }; $z })).raku,
    Q｢9｣;
is (e({ my $z = 1; sub f is rw { $z }; with f() -> $v is rw { $v = 9 }; $z })).raku,
    Q｢9｣;
is (e({ my $z = 1; sub f { $z }; with f() -> $v is rw { $v = 9 }; $z })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my $x = 1; given ($x) -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my $x = 1; given $x // 2 -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my $x; given $x // 2 -> $v is rw { $v = 9 }; $x })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my $x = 1; given True ?? $x !! 2 -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ class A117 { has $.a is rw = 1 }; my $o = A117.new; with $o.a -> $v is rw { $v = 9 }; $o.a })).raku,
    Q｢9｣;
is (e({ class A118 { has $!a = 1; method m { given $!a -> $v is rw { $v = 9 }; $!a } }; A118.new.m })).raku,
    Q｢9｣;
is (e({ class A119 { has $!a = [1]; method m { given $!a -> $v is rw { $v = 9 }; $!a } }; A119.new.m })).raku,
    Q｢9｣;
is (e({ class A120 { has $.a is rw = 1; method m { given $.a -> $v is rw { $v = 9 }; $!a } }; A120.new.m })).raku,
    Q｢9｣;
is (e({ class A121 { has $.a is rw = 1; method m { given self.a -> $v is rw { $v = 9 }; $!a } }; A121.new.m })).raku,
    Q｢9｣;
is (e({ class A122 { has @.a = 1,2; method m { given @!a[0] -> $v is rw { $v = 9 }; @!a } }; A122.new.m })).raku,
    Q｢$[9, 2]｣;
is (e({ my $s = [1,2]; given $s[0] -> $v is rw { $v = 9 }; $s })).raku,
    Q｢$[9, 2]｣;
is (e({ my $s = {a=>{b=>1}}; given $s<a><b> -> $v is rw { $v = 9 }; $s })).raku,
    Q｢${:a(${:b(9)})}｣;
is (e({ my $s = {a=>{b=>1}}; with $s<a><b> -> $v is rw { $v = 9 }; $s })).raku,
    Q｢${:a(${:b(9)})}｣;
is (e({ my $s = (1,2); given $s[0] -> $v is rw { $v = 9 }; $s })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my %h = a=>1; for %h.pairs { given .value -> $v is rw { $v = 9 } }; %h })).raku,
    Q｢${:a(9)}｣;
is (e({ my @a = 1,2; for @a { given $_ -> $v is rw { $v = 9 } }; @a })).raku,
    Q｢$[9, 9]｣;
is (e({ my @a = 1,2; for @a -> $e { given $e -> $v is rw { $v = 9 } }; @a })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my @a = 1,2; for @a <-> $e { given $e -> $v is rw { $v = 9 } }; @a })).raku,
    Q｢$[9, 9]｣;
is (e({ my @a = 1,2; for @a <-> $e { with $e -> $v is rw { $v = 9 } }; @a })).raku,
    Q｢$[9, 9]｣;
is (e({ my $x = 1; my $y := $x; given $y -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my $y := 1; given $y -> $v is rw { $v = 9 }; $y })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ our $z = 1; given $z -> $v is rw { $v = 9 }; $z })).raku,
    Q｢9｣;
is (e({ my $*z = 1; given $*z -> $v is rw { $v = 9 }; $*z })).raku,
    Q｢9｣;
is (e({ my $x = 1; { given $x -> $v is rw { $v = 9 } }(); $x })).raku,
    Q｢9｣;
is (e({ my $x = 1; given $x++ -> $v is rw { $v = 9 }; $x })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my $x = 1; given ++$x -> $v is rw { $v = 9 }; $x })).raku,
    Q｢"X::Parameter::RW"｣;
is (e({ my $x = 1; given ($x += 2) -> $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my @a = 1,2; given @a.tail -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[1, 9]｣;
is (e({ my @a = 1,2; given @a[*-1] -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[1, 9]｣;
is (e({ my @a; given @a[1] -> $v is rw { $v = 9 }; @a })).raku,
    Q｢$[Any, 9]｣;
is (e({ my int @a=1,2; given @a[1] -> $v is rw { $v = 9 }; @a })).raku,
    Q｢array[int].new(1, 9)｣;
is (e({ my $x = 1; given $x -> Int:D $v is rw { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my $x = "a"; given $x -> $v is rw where *.chars { $v = 9 }; $x })).raku,
    Q｢9｣;
is (e({ my ($x, $y) = 1, 2; given $x -> $v is rw { $v = 9; given $y -> $v is rw { $v = 8 }; $v++ }; ($x, $y) })).raku,
    Q｢$(10, 8)｣;
is (e({ my $x = 1; my $r = do with $x -> $v is rw { $v = 3 }; $x })).raku,
    Q｢3｣;
is (e({ my $x = 1; sub g { with $x -> $v is rw { $v = 3 } }; g; $x })).raku,
    Q｢3｣;
is (e({ my $x = 1; for 1..2 { my $r = do given $x -> $v is rw { next if $_ == 1; $v++ } }; $x })).raku,
    Q｢2｣;
is (e({ my $x = 1; my $r = do given $x -> $v { try { $v = 2 }; $!.^name }; $r })).raku,
    Q｢"X::AdHoc"｣;
is (e({ my $x = 1; my $r = do given $x <-> $v { when 1 { $v = 2 } ; $v = 4 }; $x })).raku,
    Q｢4｣;
is (e({ my $x = 1; my @l; for 1..3 { given $x -> $v is rw { @l.push: { $v++ } } }; .() for @l; $x })).raku,
    Q｢4｣;
is (do { my $r; with 1 -> \v { $r = v }; $r }).raku,
    Q｢1｣;
is (do { my $r; with (1,2) -> \v { $r = v }; $r }).raku,
    Q｢$(1, 2)｣;
is (do { sub f { (1,2) }; my @r; with f() -> \v { @r = v }; @r }).raku,
    Q｢[1, 2]｣;
is (do { sub f { [1,2] }; my @r; with f() -> \v { @r = v }; @r }).raku,
    Q｢[1, 2]｣;
is (do { my @r; my $x = (1,2); with $x -> \v { @r = v }; @r }).raku,
    Q｢[(1, 2),]｣;
is (do { my @r; my $x = (1,2); given $x -> \v { @r = v }; @r }).raku,
    Q｢[(1, 2),]｣;
is (do { my $x = 1; with $x -> \v { v++ }; $x }).raku,
    Q｢2｣;
is (do { my %h = a=>1; with %h<a> -> \v { v++ }; %h }).raku,
    Q｢{:a(2)}｣;
is (do { my $z = 1; sub f is rw { $z }; with f() -> \v { v++ }; $z }).raku,
    Q｢2｣;
is (do { my $r; with 5 -> \v { try v = 3; $r = $!.^name }; $r }).raku,
    Q｢"X::Assignment::RO"｣;
is (do { my $x; my $r; without $x -> \v { v = 4 }; $x }).raku,
    Q｢4｣;
is (do { my $r; with 1 -> \e { $r = e }; $r }).raku,
    Q｢1｣;
is (do { my $r = do with 1 -> \v { v + 1 }; $r }).raku,
    Q｢2｣;
is (do { my $r = do given 1 -> \v { v + 1 }; $r }).raku,
    Q｢2｣;
is (do { my $x = 1; my $r = do with $x -> \v { v = 7 }; $x }).raku,
    Q｢7｣;
is (do { my $r; with Nil // 3 -> \v { $r = v }; $r }).raku,
    Q｢3｣;
is (do { my $x = 3; my @c; with $x -> \v { @c.push: { v } }; $x = 4; @c[0]() }).raku,
    Q｢4｣;
is (do { my $r; given 1 but True -> \v { $r = v.^name }; $r }).raku,
    Q｢"Int+\{<anon|1>}"｣;
is (do { my @a = 1,2; my $r; given @a -> \v { $r = v.VAR.^name }; $r }).raku,
    Q｢"Array"｣;
is (do { my $x = 1; my $r; given $x -> \v { $r = v.VAR.^name }; $r }).raku,
    Q｢"Scalar"｣;
is (do { my $r; given 1 -> \v { $r = v.VAR.^name }; $r }).raku,
    Q｢"Int"｣;
is (do { my $s = (1,2,3).Seq; my @r; given $s -> \v { @r = v.list }; @r }).raku,
    Q｢[1, 2, 3]｣;
is (do { my @r; for 1..2 { with $_ -> \v { @r.push: v } }; @r }).raku,
    Q｢[1, 2]｣;
is (do { my @r; for 1..2 { given $_ -> \v { with v -> \w { @r.push: w } } }; @r }).raku,
    Q｢[1, 2]｣;
is (do { sub f(\p) { given p -> \v { v = 5 } }; my $x = 1; f($x); $x }).raku,
    Q｢5｣;
is (do { my $x = 1; given $x -> Int \v { v = 5 }; $x }).raku,
    Q｢5｣;
is (do { my $x = 1; if $x -> \v { v = 5 }; $x }).raku,
    Q｢5｣;
is (do { my \y = 5; given y -> \v { try v = 6; $!.^name } }).raku,
    Q｢"X::Assignment::RO"｣;
is (do { my $h = {a=>1}; my @r; given $h -> \v { for v { @r.push: $_ } }; @r.elems }).raku,
    Q｢1｣;
is (do { my $h = {a=>1,b=>2}; my @r; with $h -> \v { for v { @r.push: $_ } }; @r.elems }).raku,
    Q｢1｣;

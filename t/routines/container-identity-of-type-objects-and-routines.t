use Test;

# `=:=` compares the containers of two variables, whatever type object or routine
# they hold (#24002).
plan 28;

is (do { my @GOT; my $a = Int; my $b = Int; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a := Int; my $b := Int; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a := Int; my $b = Int; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my \a = Int; my \b = Int; @GOT.push: (a =:= b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; sub f { }; my $a = &f; my $b = &f; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; sub f { }; my &a := &f; @GOT.push: (&a =:= &f).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Int; @GOT.push: ($a =:= $a).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Int; my $b := $a; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Int; my sub f($x) { $a =:= $x }; @GOT.push: (f($a)).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a = Int; my sub f($x is rw) { $a =:= $x }; @GOT.push: (f($a)).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Int; my sub f(\x) { $a =:= x }; @GOT.push: (f($a)).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my sub f($x, $y) { $x =:= $y }; @GOT.push: (f(Int, Int)).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my sub f(\x, \y) { x =:= y }; @GOT.push: (f(Int, Int)).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Any; my $b = Any; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a := Any; my $b := Any; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my Int $a; my Int $b; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; class Row19 { has $.x; has $.y; method m { $!x =:= $!y } }; @GOT.push: (Row19.new(x => Int, y => Int).m).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a = Int; my &f = { my $b = Int; $a =:= $b }; @GOT.push: (f()).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a := Int; my &f = { my $b := Int; $a =:= $b }; @GOT.push: (f()).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $a = Nil; my $b = Nil; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a := Nil; my $b := Nil; @GOT.push: ($a =:= $b).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; sub f(Int $a, Int $b) { $a =:= $b }; @GOT.push: (f(Int, Int)).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; sub f(Int $a is copy, Int $b is copy) { $a =:= $b }; @GOT.push: (f(Int, Int)).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a = Int; $_ = Int; @GOT.push: ($a =:= $_).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; role R25[::T] { method m(\x) { T =:= x } }; class D does R25[Int] {}; @GOT.push: (D.new.m(Int)).gist; @GOT.join("|") }).raku,
    Q｢"True"｣;
is (do { my @GOT; my $h = {a => Int}; @GOT.push: ($h<a> =:= Int).gist; @GOT.join("|") }).raku,
    Q｢"False"｣;
is (do { my @GOT; my $a = Int; @GOT.push: ($a =:= Int, Int =:= $a, Int =:= Int).gist; @GOT.join("|") }).raku,
    Q｢"(False False True)"｣;
is (do { my @GOT; my $a := Int; @GOT.push: ($a =:= Int, Int =:= $a).gist; @GOT.join("|") }).raku,
    Q｢"(True True)"｣;

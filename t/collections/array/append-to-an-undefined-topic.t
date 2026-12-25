use Test;

# `.push` and its kin on an undefined `$_` or raw parameter store the new array in
# the variable, element or entry it stands for; `for flat $a, $b` hands them out.
plan 92;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @log; my ($a, $b); for $a, $b -> \x { x.push(5) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my @a; @a[2] = 1; .push(5) for @a[0], @a[1]; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5] [5] 1]"｣;
is (e({ my @log; my ($a, $b); .push(5) for flat $a, $b; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my ($a, $b) = 1, 2; for flat($a, $b) { $_ *= 10 }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(10 20)"｣;
is (e({ my @log; my ($a, $b); for $a, $b { .push(5) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my ($a, $b); for $a, $b { .append(5, 6) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5 6] [5 6])"｣;
is (e({ my @log; my ($a, $b); for $a, $b { .unshift(5) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my ($a, $b); for $a, $b -> \x { x.prepend(5) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my @a; for @a[0] { .push(5) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5]]"｣;
is (e({ my @log; my %h; for %h<a>, %h<b> { .push(5) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => [5], b => [5]}"｣;
is (e({ my @log; my %h; .push(5) for %h<a b>; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => [5], b => [5]}"｣;
is (e({ my @log; my $a; ($a,).map({ .push(5) }).eager; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; ($a,).map(-> \x { x.push(5) }).eager; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; sub f(\x) { x.push(5) }; f($a); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; sub f($x is rw) { $x.push(5) }; f($a); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; given $a { .push(5) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; given $a -> \x { x.push(5) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my Int $a; for ($a,) -> \x { try x.push(5); @log.push(($!.^name).gist) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment|(Int)"｣;
is (e({ my @log; my @a; for @a[0], @a[1] -> $x is rw { $x.push(5) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5] [5]]"｣;
is (e({ my @log; my @a; for @a[0], @a[1] <-> $x { $x.push(5) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5] [5]]"｣;
is (e({ my @log; my @a = 1, Any; for @a { .push(5) if !.defined }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 [5]]"｣;
is (e({ my @log; my @a = 1, Any; for @a -> \x { x.push(5) if !x.defined }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 [5]]"｣;
is (e({ my @log; my @a = Any, Any; .push(5) for @a; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5] [5]]"｣;
is (e({ my @log; my $a; my \x = $a; x.push(5); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; my $b := $a; $b.push(5); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my @a; my \x = @a[1]; x.push(5); @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[(Any) [5]]"｣;
is (e({ my @log; my ($a, $b) = 1, 2; for flat $a, $b -> \x { x++ }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(2 3)"｣;
is (e({ my @log; my ($a, $b) = 1, 2; for flat($a, ($b, 3)) { try $_++ }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(2 3)"｣;
is (e({ my @log; my @a = 1, 2; for flat @a { $_++ }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @log; my @a = 1, 2; for flat(@a, 5) { try $_++ }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[2 3]"｣;
is (e({ my @log; my $a = 1; my @r = flat $a, 2; $a = 9; @log.push((@r).gist); @log.join("|") })).raku,
    Q｢"[1 2]"｣;
is (e({ my @log; my $a = 1; my $r = flat($a, 2).List; $a = 9; @log.push(($r).gist); @log.join("|") })).raku,
    Q｢"(9 2)"｣;
is (e({ my @log; my $a = 1; sub f(*@x) { $a = 9; @x }; @log.push((f($a)).gist); @log.join("|") })).raku,
    Q｢"[1]"｣;
is (e({ my @log; my ($a, $b) = 1, 2; for ($a, $b).flat { $_++ }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(2 3)"｣;
is (e({ my @log; my ($a, $b) = 1, 2; flat($a, $b)[0] = 7; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"7"｣;
is (e({ my @log; my ($a, $b) = 1, 2; $_++ for flat($a, $b).reverse; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(2 3)"｣;
is (e({ my @log; my ($a, $b) = 1, 2; flat($a, $b).map({ $_++ }).eager; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(2 3)"｣;
is (e({ my @log; my ($a, $b); for ($a, $b) -> \x { x.push(5) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([5] [5])"｣;
is (e({ my @log; my ($a, $b); for $a, $b -> \x { x<k> = 5 }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(\{k => 5} \{k => 5})"｣;
is (e({ my @log; my ($a, $b); for $a, $b -> \x { x[1] = 5 }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"([(Any) 5] [(Any) 5])"｣;
is (e({ my @log; my ($a, $b); for $a, $b -> \x { x{"q"}.push: 5 }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"(\{q => [5]} \{q => [5]})"｣;
is (e({ my @log; my $a; for $a, 1 -> \x, \y { x.push(y) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[1]"｣;
is (e({ my @log; my Array $a; for ($a,) -> \x { x.push(5) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; { $_.push(5) }($a); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my ($a, $b) = 1, 2; for flat $a, $b { $a = 5; @log.push(($_).gist) }; @log.join("|") })).raku,
    Q｢"5|2"｣;
is (e({ my @log; my Int $a; given $a { try .push(5) }; @log.push(($!.^name).gist); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment|(Int)"｣;
is (e({ my @log; my @a; given @a[1] { .push(5) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[(Any) [5]]"｣;
is (e({ my @log; my %h; given %h<a> { .append(5, 6) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => [5 6]}"｣;
is (e({ my @log; my $a; with $a { .push(5) } else { .push(6) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[6]"｣;
is (e({ my @log; my $a; .unshift(5) given $a; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; given $a { .push(5); .push(6); @log.push(($_).gist) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5 6]|[5 6]"｣;
is (e({ my @log; try { given Any { .push(5) } }; @log.push(($!.^name).gist); @log.join("|") })).raku,
    Q｢"X::Assignment::RO"｣;
is (e({ my @log; my @a; given @a[0] { given 3 { }; .push(5) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[5]]"｣;
is (e({ my @log; my $a; for $a { for 1 { }; .push(5) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; sub f { given $a { .push(5) } }; f; f; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5 5]"｣;
is (e({ my @log; my $a; given $a { my &c = { $_.push(5) }; c($_) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my $a; given $a { for ^2 { }; my $p = -> { .push(5) }; $p() }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my @a = 1, Any, 3; for @a { .push(5) without $_ }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[1 [5] 3]"｣;
is (e({ my @log; my $a; given $a { .push(5) }; given $a { .push(6) }; $a.push(7); @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[5 6 7]"｣;
is (e({ my @log; my %h; .push(5) for %h<a>, %h<b>; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => [5], b => [5]}"｣;
is (e({ my @log; my %h; .ASSIGN-KEY("k", 5) for %h<a>; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => \{k => 5}}"｣;
is (e({ my @log; my $a; given $a { .ASSIGN-POS(1, 5) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[(Any) 5]"｣;
is (e({ my @log; my $a; without $a { .push(6) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[6]"｣;
is (e({ my @log; my @a; without @a[0] { .push(6) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[6]]"｣;
is (e({ my @log; my %h; without %h<a> { .push(6) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{a => [6]}"｣;
is (e({ my @log; my @a; with @a[0] { @log.push(("d").gist) } else { .push(6) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[6]]"｣;
is (e({ my @log; my ($a, $b); with $a { @log.push(("d").gist) } orwith $b { @log.push(("e").gist) } else { .push(6) }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"((Any) [6])"｣;
is (e({ my @log; my ($a, $b); with $a { @log.push(("d").gist) } orwith $b { @log.push(("e").gist) } else { $_ = 6 }; @log.push(($a, $b).gist); @log.join("|") })).raku,
    Q｢"((Any) 6)"｣;
is (e({ my @log; my $a; with $a { @log.push(("d").gist) } else -> $x { @log.push(($x).gist); try { $x = 3 }; @log.push(($!.^name).gist) }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"(Any)|X::AdHoc|(Any)"｣;
is (e({ my @log; my $a; with $a { @log.push(("d").gist) } else -> $x is rw { $x = 3 }; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @log; my $n = 0; sub f { $n++; Int }; with f() { @log.push(("d").gist) } else { @log.push(($_).gist) }; @log.push(($n).gist); @log.join("|") })).raku,
    Q｢"(Int)|1"｣;
is (e({ my @log; my $a; .push(6) without $a; @log.push(($a).gist); @log.join("|") })).raku,
    Q｢"[6]"｣;
is (e({ my @log; my @a; .push(6) without @a[1]; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[(Any) [6]]"｣;
is (e({ my @log; my $a; with $a { @log.push(("d").gist) } else { @log.push(($_ =:= $a).gist) }; my $b = 1; with $b { @log.push(($_ =:= $b).gist) }; @log.join("|") })).raku,
    Q｢"True|True"｣;
is (e({ my @log; my ($a, @b); with $a { @log.push(("d").gist) } orwith @b[1] { @log.push(("e").gist) } else { $_ = 6 }; @log.push(($a, @b).gist); @log.join("|") })).raku,
    Q｢"((Any) [(Any) 6])"｣;
is (e({ my @log; my $a; with $a { @log.push(("d").gist) } else { $a = 4; @log.push(($_).gist) }; @log.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @log; my Int $a; { $_.push(5) }($a); @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @log; my Int $a; for $a { .push(5) }; @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @log; my Int $a; given $a { .push(5) }; @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @log; my Int $a; sub f(\x) { x.push(5) }; f($a); @log.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @log; my @x = 1, 2; given @x { .push(5) }; @log.push((@x).gist); my $z; given $z // @x { .push(6) }; @log.push((@x).gist); @log.join("|") })).raku,
    Q｢"[1 2 5]|[1 2 5 6]"｣;
is (e({ my @log; my @a = 1; with @a[0] { $_ = 5 } else { .push(6) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[5]"｣;
is (e({ my @log; my @a = 1; with @a[0] { @log.push(($_).gist) } else { .push(6) }; @log.push((@a).gist); @a[0] = 3; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"1|[1]|[3]"｣;
is (e({ my @log; my %h; with %h<x> { @log.push(("no").gist) } else { @log.push(($_).gist) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"(Any)|\{}"｣;
is (e({ my @log; my %h; with %h<x> { @log.push(("no").gist) } else { .push(1) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{x => [1]}"｣;
is (e({ my @log; my @a; with @a[2] { @log.push(("no").gist) } else -> $x { @log.push(($x).gist) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(Any)|[]"｣;
is (e({ my @log; my @a; with @a[2] { @log.push(("no").gist) } else { my $c = { $_ }; @log.push(($c()).gist) }; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"(Any)|[]"｣;
is (e({ my @log; my class CP { method push(*@) { "mine" } }; given CP { @log.push((.push(5)).gist) }; my $c = CP; given $c { @log.push((.push(5)).gist) }; @log.join("|") })).raku,
    Q｢"mine|mine"｣;
is (e({ my @log; given Int { try .push(5); @log.push(($!.^name).gist); @log.push(($!.message).gist) }; @log.join("|") })).raku,
    Q｢"X::Assignment::RO|Cannot modify an immutable 'Int' type object"｣;
is (e({ my @log; my @a = [1],[2]; given @a[1] { .push(5) }; .push(7) for @a; @log.push((@a).gist); @log.join("|") })).raku,
    Q｢"[[1 7] [2 5 7]]"｣;
is (e({ my @log; my %h; with %h<x><y> { @log.push(("no").gist) } else { .push(1) }; @log.push((%h).gist); @log.join("|") })).raku,
    Q｢"\{x => \{y => [1]}}"｣;

# The list does not hold the variable it is stored in.
{
    my $l = (1, 2, 3);
    $l = flat($l, 4);
    is ~$l, '1 2 3 4', '$l = flat($l, 4) holds the old value of $l';
}

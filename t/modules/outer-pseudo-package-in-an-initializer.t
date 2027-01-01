use Test;

# In `sub f { my $n = $OUTER::n }` the initializer reads the variable around the
# sub, not the new `$n`, which has no value yet (#26091). The same for writes,
# binds and the other spellings of an outer variable.

plan 102;

# Each case is a program of its own: the variable is the unit's.
sub says($code, $expected) {
    is run($*EXECUTABLE, '-e', $code, :out).out.slurp(:close).words.join(' '), $expected, $code;
}

says ｢my $n = 5; my $c = { $n }; sub f { my $n = $OUTER::n; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = $OUTER::n; say $n }; f; f; f｣,
    '5 5 5';
says ｢my $n = 5; my $c = { $n++ }; sub f { my $n = $OUTER::n; say $n }; f; $c(); f｣,
    '5 6';
says ｢my $n = 5; sub f { my $n = $OUTER::n; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $m = $OUTER::n; say $m }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = 1; say $OUTER::n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = $OUTER::n + 1; $OUTER::n = 9; say $n, $OUTER::n }; f; say $n; say $c()｣,
    '69 9 9';
says ｢my $n = 5; my $c = { $n }; my &f = { my $n = $OUTER::n; say $n }; f()｣,
    '5';
says ｢my $n = 5; my $c = { $n }; { my $n = $OUTER::n; say $n }｣,
    '5';
says ｢my $n = 5; my $c = { $n }; class C { method m { my $n = $OUTER::OUTER::n; say $n } }; C.m; C.m｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; class C { method m { my $n = $OUTER::n; say $n // "u" } }; C.m; C.m｣,
    'u u';
says ｢my $n = 5; my $c = { $n }; for ^2 { my $n = $OUTER::n; say $n }｣,
    '5 5';
says ｢my @n = 5, 6; my $c = { @n }; sub f { my @n = @OUTER::n; say @n }; f; f｣,
    '[5 6] [5 6]';
says ｢my %n = a => 1; my $c = { %n }; sub f { my %n = %OUTER::n; say %n }; f; f｣,
    '{a => 1} {a => 1}';
says ｢my $n = 5; my $c = { $n }; sub f { my $n := $OUTER::n; say $n; $n = 8 }; f; say $n; say $c()｣,
    '5 8 8';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = OUTER::<$n>; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = OUTER::MY::<$n>; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = UNIT::<$n>; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = OUTERS::<$n>; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = $UNIT::n; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { sub g { my $n = $OUTER::OUTER::n; say $n }; g }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = 7; sub g { my $n = $OUTER::n; say $n }; g }; f; f｣,
    '7 7';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = 7; my $d = { $n }; sub g { my $n = $OUTER::n; say $n }; g }; f; f｣,
    '7 7';
says ｢my $n = 5; my $c = { $n }; sub f { { my $n = $OUTER::OUTER::n; say $n } }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my Int $n = $OUTER::n; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my int $n = $OUTER::n; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { state $n = $OUTER::n; say $n++ }; f; f｣,
    '5 6';
says ｢my $n = 5; my $c = { $n }; sub f { my ($n, $k) = $OUTER::n, 2; say $n, $k }; f｣,
    '52';
says ｢my $n = 5; my $c = { $n }; sub f($n = $OUTER::n) { say $n }; f｣,
    '(Any)';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = do { $OUTER::OUTER::n }; say $n }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = 3 + $OUTER::n; my $k = { $n }; say $k() }; f; f｣,
    '8 8';
says ｢my $n = 5; my $c = { $n }; sub f { (1,2).map({ my $n = $OUTER::OUTER::n; $n }).join.say }; f; f｣,
    '55 55';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = EVAL '$OUTER::n'; say $n // "u" }; f｣,
    'u';
says ｢my $n = 5; my $c = { $n }; multi f { my $n = $OUTER::n; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; my sub f { my $n = $OUTER::n; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { our $n = $OUTER::n; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { for ^2 { say $OUTER::OUTER::n; my $n = 8; my $k = { $n } } }; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { say $OUTER::n; my $n = 8; my $k = { $n }; say $OUTER::n }; f; f｣,
    '5 5 5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my $k = { $OUTER::OUTER::n }; my $n = 8; say $k(); my $j = { $n } }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my $k = { $OUTER::n }; my $n = 8; say $k(); my $j = { $n } }; f; f｣,
    '8 8';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = { $OUTER::OUTER::n }(); say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = (1,2).map({ $OUTER::OUTER::n + $_ }).join; say $n }; f; f｣,
    '67 67';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = ($OUTER::n = 6); say $n }; f; say $n; say $c()｣,
    '6 6 6';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = $OUTER::n++; say $n }; f; say $n; say $c()｣,
    '5 6 6';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = ($OUTER::n += 2); say $n }; f; f; say $n; say $c()｣,
    '7 9 9 9';
says ｢my $n = 5; sub f { my $n = ($OUTER::n += 2); say $n }; f; f; say $n｣,
    '7 9 9';
says ｢my $n = 5; sub f { my $n = $OUTER::n++; say $n }; f; say $n｣,
    '5 6';
says ｢my @n = 5; sub f { my @n = @OUTER::n.push(3); say @n }; f; f; say @n｣,
    '[5 3] [5 3 3] [5 3 3]';
says ｢my @n = 5; my $c = { @n }; sub f { my @n = @OUTER::n.push(3); say @n }; f; f; say @n; say $c()｣,
    '[5 3] [5 3 3] [5 3 3] [5 3 3]';
says ｢my $n = 5; sub f { my $n = (sub { $OUTER::OUTER::n })(); say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; sub f { my $n = try { $OUTER::OUTER::n }; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; sub f { my $n = gather { take $OUTER::OUTER::n }; say $n }; f; f｣,
    '(5) (5)';
says ｢my $n = 5; sub f { my $n = 1 if $OUTER::n; say $n }; f; f｣,
    '1 1';
says ｢my $n = 5; sub f { if (my $n = $OUTER::n) { say $n } }; f; f｣,
    '5 5';
says ｢my $n = 5; sub f { say (my $n = $OUTER::n); say $n }; f; f｣,
    '5 5 5 5';
says ｢my $n = 5; sub f { constant $n = 3; say $OUTER::n }; f; f｣,
    '5 5';
says ｢my $n = 5; sub f { my ($n) = $OUTER::n; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; sub f { my $n = "a$OUTER::n"; say $n }; f; f｣,
    'a5 a5';
says ｢my $n = 5; for ^2 { my $n = $OUTER::n; say $n; $n = 9 }; say $n｣,
    '5 5 5';
says ｢my $n = 5; for ^2 { my $n = $OUTER::n; my $c = { $n }; say $c(); $n = 9 }; say $n｣,
    '5 5 5';
says ｢my $n = 5; class A { has $.x = $OUTER::n; method g { my $n = $!x; $n } }; say A.new.g｣,
    '(Any)';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = $OUTERS::n; say $n }; f; f｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; class C { method m { my $n = $OUTERS::n; say $n } }; C.m; C.m｣,
    '5 5';
says ｢my $n = 5; my $c = { $n }; sub f { my $n = OUTER::{'$n'}; say $n // "u" }; f｣,
    '5';
says ｢my $n = 5; my $c = { $n }; sub f { my $k = '$n'; my $n = OUTER::{$k}; say $n // "u" }; f｣,
    '5';
says ｢my $n = 5; { my $n = ($OUTER::n = 6); say $n }; say $n｣,
    '6 6';
says ｢my $n = 5; my $c = { $n }; { my $n = ($OUTER::n = 6); say $n }; say $n; say $c()｣,
    '6 6 6';
says ｢my $n = 5; my $c = { $n }; { $OUTER::n = 6; say $c(); my $n = 3; say $n }; say $n; say $c()｣,
    '6 3 6 6';
says ｢my $n = 5; my $c = { $n }; for ^2 { $OUTER::n += 2; say $c(); my $n = 3; my $k = { $n }; say $n }; say $n; say $c()｣,
    '7 3 9 3 9 9';
says ｢my $n = 5; my $c = { $n }; for ^2 { say $OUTER::n; say $c(); my $n = 3; my $k = { $n }; say $n }; say $n; say $c()｣,
    '5 5 3 5 5 3 5 5';
says ｢my $n = 5; my $c = { $n }; for ^2 { my $n = $OUTER::n++; my $k = { $n }; say $n }; say $n; say $c()｣,
    '5 6 7 7';
says ｢my $n = 5; my $c = { $n }; sub f { for ^2 { $OUTER::OUTER::n++; my $n = 3; my $k = { $n }; say $n } }; f; say $n; say $c()｣,
    '3 3 7 7';
says ｢my $n = 5; my $c = { $n }; sub f { $OUTER::n++; my $n = 3; my $k = { $n }; say $n }; f; f; say $n; say $c()｣,
    '3 3 7 7';
says ｢my $n = 5; my $c = { $n }; sub f { $OUTER::n++; my $n = 3; say $n }; f; f; say $n; say $c()｣,
    '3 3 7 7';
says ｢my $n = 5; sub f { $OUTER::n++; say $OUTER::n; my $n = 3; say $n }; f; f; say $n｣,
    '6 3 7 3 7';
says ｢my @n = 5; sub f { @OUTER::n.push: 1; my @n = 3; say @n }; f; f; say @n｣,
    '[3] [3] [5 1 1]';
says ｢my $n = 5; sub f { { $OUTER::OUTER::n := 7; my $n = 3; say $n } }; f; say $n｣,
    '3 7';
says ｢my $n = 5; sub f { my $n := ($OUTER::n := 7); say $n }; f; say $n｣,
    '7 7';
says ｢my $n = 5; while $n < 8 { my $n = $OUTER::n; $OUTER::n++; say $n }; say $n｣,
    '5 6 7 8';
says ｢my $n = 5; loop (my $i = 0; $i < 2; $i++) { my $n = $OUTER::n + 1; $OUTER::n = $n }; say $n｣,
    '7';
says ｢my $n = 5; sub f { loop (my $i = 0; $i < 2; $i++) { my $n = $OUTER::OUTER::n + 1; $OUTER::OUTER::n = $n } }; f; f; say $n｣,
    '9';
says ｢my $n = 5; sub f { if 1 { my $n = $OUTER::OUTER::n + 1; $OUTER::OUTER::n = $n } }; f; f; say $n｣,
    '7';
says ｢my $n = 5; sub f { if 1 { say $OUTER::OUTER::n; }; my $n = 2; say $n }; f; f; say $n｣,
    '5 2 5 2 5';
says ｢module M { my $n = 5; our sub f { my $n = $OUTER::n; say $n; $OUTER::n++ } }; M::f; M::f｣,
    '5 6';
says ｢class M { my $n = 5; method f { my $n = $OUTER::n; say $n; $OUTER::n++ } }; M.f; M.f｣,
    '5 6';
says ｢my $n = 5; sub f($x) { my $n = $OUTER::n; f($x - 1) if $x; say $n; $OUTER::n++ }; f(2); say $n｣,
    '5 5 5 8';
says ｢sub g { my $n = 5; my sub f { my $n = $OUTER::n; say $n; $OUTER::n++ }; f; f; $n }; say g; say g｣,
    '5 6 7 5 6 7';
says ｢my $n = 5; sub f { my $m := $OUTER::n; $m = 8; say $m }; f; say $n｣,
    '8 8';
says ｢my $n = 5; sub f { my $n = 1; my $m := $OUTER::n; $m = 8; say $m }; f; say $n｣,
    '8 8';
says ｢my $n = 5; sub f { my $n := $OUTER::n; $n = 8; say $n }; f; say $n｣,
    '8 8';
says ｢my $n = 5; { my $n := $OUTER::n; $n = 8; say $n }; say $n｣,
    '8 8';
says ｢my $n = 5; my $c = { $n }; { my $n := $OUTER::n; $n = 8; say $n }; say $n; say $c()｣,
    '8 8 8';
says ｢my $n = 5; sub g(\x) { x = 8 }; sub f { my $n = g($OUTER::n); say $n }; f; say $n｣,
    '8 8';
says ｢my $n = 5; sub g($x is rw) { $x = 8 }; sub f { my $n = g($OUTER::n); say $n }; f; say $n｣,
    '8 8';
says ｢my $n = 5; sub g(\x) { x = 8 }; sub f { my $n = 1; g($OUTER::n); say $n }; f; say $n｣,
    '1 8';
says ｢my @n = 5; sub f { my @n := @OUTER::n; @n.push: 8; say @n }; f; say @n｣,
    '[5 8] [5 8]';
says ｢my $n = 5; sub f { my $n = (a => $OUTER::n); $n.value = 8; say $n }; f; say $n｣,
    'a => 8 8';
says ｢my $n = 5; sub f { my $n = \($OUTER::n); say $n }; f; say $n｣,
    '\(5) 5';
says ｢my $n = 5; sub f { my $n = [$OUTER::n,]; say $n }; f; say $n｣,
    '[5] 5';
says ｢my $n = 5; sub f { my $n := do { $OUTER::OUTER::n }; say $n }; f; say $n｣,
    '5 5';
says ｢my $n = 5; sub f { my $n := OUTER::<$n>; say $n; $n = 7 }; f; say $n｣,
    '5 7';
says ｢my $n = 5; sub f { my \n = $OUTER::n; say n; n = 7 }; f; say $n｣,
    '5 7';

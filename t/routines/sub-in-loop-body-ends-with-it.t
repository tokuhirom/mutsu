use Test;

# A sub declared in the body of a loop or in a branch used for its value is
# lexical to that block (#24390).

plan 30;

sub ll { 'outer' }

sub row($want, &c) {
    my $got = try c().raku;
    is $! ?? $!.^name !! $got, $want, 'row ' ~ ++$;
}

row q‹"outer"›, { my $f = 1; if $f { my sub ll { 1 }; ll() }; ll() };
row q‹"outer"›, { my $f = 0; if $f { 1 } else { my sub ll { 1 }; ll() }; ll() };
row q‹"outer"›, { my $r; { my $f = 1; if $f { my sub ll { 1 }; ll() } }; ll() };
row q‹"outer"›, { my $f = 1; with $f { my sub ll { 1 }; ll() }; ll() };
row q‹"outer"›, { my $f = 1; while $f-- { my sub ll { 1 }; ll() }; ll() };
row q‹"outer"›, { my $f = 1; loop { my sub ll { 1 }; ll(); last }; ll() };
row q‹"outer"›, { my $f = 1; repeat { my sub ll { 1 }; ll(); } while 0; ll() };
row q‹"outer"›, { for ^2 { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { given 1 { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { given 1 { when 1 { my sub ll { 1 }; ll(); } }; ll() };
row q‹"outer"›, { my $x = do { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { my $f = 1; my $x = do if $f { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { my $x = try { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { { my sub ll { 1 }; ll(); }; ll() };
row q‹"outer"›, { my @x = gather { my sub ll { 1 }; take ll(); }; @x.elems; ll() };
row q‹X::TypeCheck::Assignment›, { my &e = do unless 0 { my sub zz { 1 }; { zz() } }; e() };
row q‹X::TypeCheck::Assignment›, { my &e = do if 1 { my sub zz { 2 }; { zz() } }; e() };
row q‹3›, { my &e = do { my $i = 0; my &r; while $i++ < 1 { my sub zz { 3 }; &r = { zz() } }; &r }; e() };
row q‹0›, { my &e; loop (my $i = 0; $i < 2; $i++) { my $j = $i; my sub zz { $j }; &e //= { zz() } }; e() };
row q‹[0, 2, 2, 4, 4, 6]›, { my @s = gather { my $i = 0; while $i < 3 { my sub zz { $i * 2 }; take zz(); $i++; take zz() } }; @s };
row q‹[1, 2, 3]›, { my $i = 0; my @x = do while $i < 3 { my sub zz { $i }; $i++; zz() }; @x };
row q‹1›, { my $i = 0; OUT: while $i < 3 { my sub zz { last OUT }; $i++; loop { zz() } }; $i };
row q‹41›, { sub f { my $i = 0; repeat { my sub zz { $i }; return zz() + 40 if $i; $i++ } while $i < 5 }; f() };
row q‹10›, { sub f { if 1 { my sub rec($n) { $n ?? $n + rec($n - 1) !! 0 }; rec(4) } }; f() };
row q‹10›, { sub f($n) { if $n { my sub zz { $n }; f($n - 1) + zz() } else { 0 } }; f(4) };
row q‹(5, 5, 5)›, { my $s = (loop { my sub zz { 5 }; zz() }); $s[^3] };
row q‹"2is"›, { my $i = 0; while $i++ < 2 { my multi zz(Int) { 'i' }; my multi zz(Str) { 's' }; $i ~= zz(1) ~ zz('a') if $i == 2; last if $i ~~ Str }; $i };
row q‹2›, { my $i = 0; my $f = 1; my &g = $f ?? do if $f { my sub zz { $i++ }; &zz } !! 1; g(); g(); $i };

# A sub of one scope is not taken for the same-named, same-bodied sub of the next.
my &x = { my $f = 1; if $f { my $v = 1; my sub b { $v }; b(); $v } };
x();
my &y = { my $v = 2; my sub b { $v }; b(); };
is y(), 2, 'a sub of an earlier if branch does not answer for a later one';
nok (try EVAL 'b()'), 'nor is it visible after the branch';

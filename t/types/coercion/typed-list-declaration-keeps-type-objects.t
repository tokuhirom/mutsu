use Test;

# `my Cool ($c, $d) = Int, Str` assigns the type objects (#24198).

plan 23;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my Cool ($c, $d) = Int, Str; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Str)"｣;
is (e({ my @o; my Mu ($o, $p) = Any, 3; @o.push(($o.raku, $p).gist); @o.join("|") })).raku,
    Q｢"(Any 3)"｣;
is (e({ my @o; my Any ($i, $j) = Int, Nil; @o.push(($i.raku, $j.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Any)"｣;
is (e({ my @o; state Cool ($c, $d) = Int, Str; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Str)"｣;
is (e({ my @o; my (Cool $c, Mu $d) = Int, Any; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Any)"｣;
is (e({ my @o; my Int ($c, $d) = 1; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(1 Int)"｣;
is (e({ my @o; my Int ($c, $d) = Str, 1; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; my Cool ($c, $d) = Any, 1; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; my Cool ($c, $d); @o.push(($c.raku, $d.raku).gist); ($c, $d) = Int, Str; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Cool Cool)|(Int Str)"｣;
is (e({ my @o; my Mu ($c, $d) = Mu, Nil; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Mu Mu)"｣;
is (e({ my @o; my Mu ($c, %h) = Any, 'a', Any; @o.push(($c.raku, %h.raku).gist); @o.join("|") })).raku,
    Q｢"(Any (my Mu \% = :a(Any)))"｣;
is (e({ my @o; my Cool ($c, $d) = (Int, Str); $c = 5; @o.push(($c, $d.raku).gist); $c = Nil; @o.push(($c.raku).gist); @o.join("|") })).raku,
    Q｢"(5 Str)|Cool"｣;
is (e({ my @o; my Int:D ($c, $d) = 1, 2; @o.push(($c, $d).gist); @o.join("|") })).raku,
    Q｢"(1 2)"｣;
is (e({ my @o; my Int:D ($c, $d) = 1, Int; @o.push(($c, $d).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; my Cool ($c is default(3), $d) = Nil, Int; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(3 Int)"｣;
is (e({ my @o; my @l = Int, Str; my Cool ($c, $d) = @l; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Str)"｣;
is (e({ my @o; class A19 { }; class B19 is A19 { }; my A19 ($c, $d) = B19, A19; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(B19 A19)"｣;
is (e({ my @o; my ($a, $b) = Int, Str; @o.push(($a.raku, $b.raku).gist); @o.join("|") })).raku,
    Q｢"(Int Str)"｣;
is (e({ my @o; my Mu ($a, $b) := (Any, Int); @o.push(($a.raku, $b.raku).gist); @o.join("|") })).raku,
    Q｢"(Any Int)"｣;
is (e({ my @o; my Cool $x = Int; @o.push(($x.raku).gist); my Mu $y = Any; @o.push(($y.raku).gist); @o.join("|") })).raku,
    Q｢"Int|Any"｣;
is (e({ my @o; my Any ($i, $j) = Mu, Int; @o.push(($i.raku).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; for ^2 { my Cool ($c, $d) = Int, Str; @o.push(($c.raku, $d.raku).gist) }; @o.join("|") })).raku,
    Q｢"(Int Str)|(Int Str)"｣;
is (e({ my @o; my Int(Cool) ($c, $d) = "3", Int; @o.push(($c.raku, $d.raku).gist); @o.join("|") })).raku,
    Q｢"(3 Int)"｣;

use Test;

# `my Mu ($x, $y) = ...` keeps the type objects it is assigned (#24251).
plan 16;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my Mu ($x) = Any; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my Mu ($x, $y) = Any, Int; @o.push(($x.raku, $y.raku).gist); @o.join("|") })).raku,
    Q｢"(Any Int)"｣;
is (e({ my @o; my Mu ($x, $y) = Any; @o.push(($x.raku, $y.raku).gist); @o.join("|") })).raku,
    Q｢"(Any Mu)"｣;
is (e({ my @o; my ($x, $y) = Mu, Any; @o.push(($x.raku, $y.raku).gist); @o.join("|") })).raku,
    Q｢"(Mu Any)"｣;
is (e({ my @o; my Mu $x = Any; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my Mu ($x) = (Any,); @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my Mu ($x) = Nil; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Mu"｣;
is (e({ my @o; my Mu ($x); ($x) = Any; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my Mu ($x); $x = Any; @o.push(($x.raku).gist); ($x,) = Cool, 1; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any|Cool"｣;
is (e({ my @o; my (Mu $x, Mu $y) = Any, Mu; @o.push(($x.raku, $y.raku).gist); @o.join("|") })).raku,
    Q｢"(Any Mu)"｣;
is (e({ my @o; my (Mu $x = 5) = Any; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; our Mu ($p, $q) = Any, 1; @o.push(($p.raku, $q.raku).gist); @o.join("|") })).raku,
    Q｢"(Any 1)"｣;
is (e({ my @o; state Mu ($p, $q) = Any, 1; @o.push(($p.raku, $q.raku).gist); @o.join("|") })).raku,
    Q｢"(Any 1)"｣;
is (e({ my @o; my @s = Any, Mu; my Mu ($p, $q) = @s; @o.push(($p.raku, $q.raku).gist); @o.join("|") })).raku,
    Q｢"(Any Mu)"｣;
is (e({ my @o; my Mu ($x) = [Any]; @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my Mu ($x, $y) = 1, Any; ($x, $y) = $y, $x; @o.push(($x.raku, $y.raku).gist); @o.join("|") })).raku,
    Q｢"(Any 1)"｣;

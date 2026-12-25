use Test;

# `%h{%k}` is a slice by the pairs of `%k`, also where a container is wanted.
plan 18;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{%h})).gist); @o.join("|") })).raku,
    Q｢"(Any,)"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{$(%h)})).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; my %h = a=>1; my @a = 1,2; sub f(\x) {x.raku}; @o.push((f(@a[%h])).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my %h = a=>1; my @a = 1,2; @o.push(({ @a[%h] }().raku).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my %h = a=>1; my @a = 1,2; @o.push((@a[%h].raku).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{Map.new((a=>1))})).gist); @o.join("|") })).raku,
    Q｢"(Any,)"｣;
is (e({ my @o; my %h = a=>1; @o.push((%h{Map.new((a=>1))}.raku).gist); @o.join("|") })).raku,
    Q｢"(Any,)"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{set("a")})).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my %h = a=>1; @o.push((%h{set("a")}.raku).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{("a",).Seq})).gist); @o.join("|") })).raku,
    Q｢"(1,)"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{bag("a")})).gist); @o.join("|") })).raku,
    Q｢"1"｣;
is (e({ my @o; my %h = a=>1; sub f(\x) {x.raku}; @o.push((f(%h{"a".Slip})).gist); @o.join("|") })).raku,
    Q｢"(1,)"｣;
is (e({ my @o; my @a = 1,2; @o.push(({ @a[(0,1).Seq] }().raku).gist); @o.join("|") })).raku,
    Q｢"(1, 2)"｣;
is (e({ my @o; my @a = 1,2; @o.push(({ @a[set(1)] }().raku).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my @a = 1,2; @o.push((@a[set(1)].raku).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; my %h = a=>1; my $x := { %h{("a", "b").Seq} }(); $x[0] = 5; @o.push((%h).gist); @o.join("|") })).raku,
    Q｢"\{a => 5}"｣;
is (e({ my @o; my %h = a=>1; my $x := { %h{Empty} }(); @o.push(($x.raku).gist); @o.join("|") })).raku,
    Q｢"()"｣;
is (e({ my @o; my %h; my %k = a=>1; my $x := %h{%k}; @o.push(($x.raku, %h).gist); @o.join("|") })).raku,
    Q｢"((Any,) \{})"｣;

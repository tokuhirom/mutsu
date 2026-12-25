use Test;

# A sub declared in a block binds an element argument's container, as a sub of
# the unit does: `do { sub f($c is rw) { $c = 7 }; f(@i[0]) }`.
plan 8;

is (do { my @o; my @i=1,2; my $r = do { sub f(\c) { c=7 }; f(@i[0]) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @o; my @i=1,2; my $r = do { sub f($c is rw) { $c=7 }; f(@i[0]) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2]"｣;
is (do { my @o; my %h=a=>1; my $r = do { sub f($c is rw) { $c=7 }; f(%h<a>) }; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 7}"｣;
is (do { my @o; my @i=1,2; if 1 { sub f(*@c) { @c[0]=7 }; f(|@i) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2; my $r = do { sub f($c is rw) { $c=7 }; f(@i[1] // 5) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 7]"｣;
is (do { my @o; class Row75 { has $.x is rw = 1 }; my $o = Row75.new; my $r = do { sub f($c is rw) { $c=7 }; f($o.x) }; @o.push: ($o.x).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @i=1,2; for 1 { sub f($c is rw) { $c++ }; f(@i[0]); f(@i[*-1]) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 3]"｣;
is (do { my @o; my @i=1,2; my $r = do { sub f(@c) { @c[0]=7 }; f(@i[0,1]) }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 2]"｣;

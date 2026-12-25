use Test;

# What `.first` answers with an adverb is no container of the array (#24002).
plan 17;

is (do { my @GOT; my @a = 1, 2, 3; @a.first(* > 1, :v) = 99; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 99 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first = 99; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[99 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(2) = 99; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 99 3]"｣;
is (do { my @GOT; my $x = 1; my $y = 2; ($x, $y).first(* > 1) = 9; @GOT.push: ($y).gist; @GOT.join("|") }).raku,
    Q｢"9"｣;
is (do { my @GOT; my @a = 1, 2, 3; my $x := @a.first(* > 1); $x = 9; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 9 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; my sub f(\x) { x = 4 }; f(@a.first(* > 1)); @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 4 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(* > 1)++; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 3 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @GOT.push: (@a.first(* < 3, :end)).gist; @GOT.join("|") }).raku,
    Q｢"2"｣;
is (do { my @GOT; my %h = a=>1; %h.first(*.value).value = 5; @GOT.push: (%h).gist; @GOT.join("|") }).raku,
    Q｢"\{a => 5}"｣;
is (do { my @GOT; my @a = 1, 2, 3; try @a.first(* > 1, :end) = 99; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to a readonly variable or a value|[1 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; try @a.first(* > 1, :k) = 99; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (1)|[1 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; try @a.first(* > 1, :p) = 99;  @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Pair (1 => 2)|[1 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; try @a.first(* > 7) = 99;  @GOT.push: ($!.^name).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"X::Assignment::RO|[1 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; my $x := @a.first(* > 1, :end); try $x = 9; @GOT.push: ($!.^name).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"X::AdHoc|[1 2 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(:end) = 5; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 5]"｣;
is (do { my @GOT; my @a = 1, 2, 3; @a.first(* > 1, :!end) = 5; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 5 3]"｣;
is (do { my @GOT; my @a = 1, 2, 3; try { .++ for @a.first(* < 3, :end) }; @GOT.push: ($!.^name).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"X::Multi::NoMatch|[1 2 3]"｣;

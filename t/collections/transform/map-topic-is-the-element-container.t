use Test;

# The topic of a `.map` block over an Array is the element itself: what the
# block makes of `$_` (a Pair, a closure, a `:=` alias, what a routine it is
# given to keeps) writes through to the array (#23935).
plan 77;

is (do { my @o; my @i=1,2,3; my @p=@i.map({ a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ a => $_ }); @o.push: (@p[0].value.VAR.name).gist; @o.join("|") }).raku,
    Q｢"\@i"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ a => $_ }).list; @i[0]=7; @o.push: (@p[0].value).gist; @o.join("|") }).raku,
    Q｢"7"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ :$_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ Pair.new('a',$_) }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ ($_, 1) }); @p[0][0] = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ [$_, 1] }); @p[0][0] = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ my $x := $_; -> { $x++ } }); @p[0](); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ -> { $_++ } }); @o.push: (@p.elems).gist; @p[0](); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"3|[2 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map(-> $v is rw { a => $v }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map(-> \v { a => v }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map(-> $v { a => $v }); try { @p[0].value = 9; }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ a => $^v }); try { @p[0].value = 9; }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.grep({ $_ > 1 }).map({ a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 9 3]"｣;
is (do { my @o; my @i=1,2,3; sub f(\x) { a => x }; my @p=@i.map({ f($_) }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; sub f($x is rw) { a => $x }; my @p=@i.map({ f($_) }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ $_ }); @p[0] = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my $p=@i.map({ $_ }).List; $p[0] = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my %h=a=>1; my @p=%h.values.map({ z => $_ }); @p[0].value = 9; @o.push: (%h).gist; @o.join("|") }).raku,
    Q｢"\{a => 9}"｣;
is (do { my @o; my @i=1,2,3; my @p=(1,2,3).map({ a => $_ }); try { @p[0].value = 9 }; @o.push: ($!.^name).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"X::Assignment::RO|[a => 1 a => 2 a => 3]"｣;
is (do { my @o; my $x=1; my @p=($x,2).map({ a => $_ }); @p[0].value = 9; @o.push: ($x).gist; @o.join("|") }).raku,
    Q｢"9"｣;
is (do { my @o; my Int @i=1,2,3; my @p=@i.map({ a => $_ }); try { @p[0].value = "x" }; @o.push: ($!.^name).gist; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"X::TypeCheck::Assignment|[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ a => $_ }); @i.push(4); @i[0]=5; @o.push: (@p.raku).gist; @o.join("|") }).raku,
    Q｢"[:a(5), :a(2), :a(3)]"｣;
is (do { my @o; my @i=1,2,3; my %h=@i.map({ $_ => $_ }); %h<1> = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ (a => $_).value = 5 }); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[5 5 5]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ my $c = \($_); $c[0] = 5; 1 }); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[5 5 5]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.sort.map({ a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.reverse.map({ a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2 9]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map({ :a($_) }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=@i.map: { "x" => $_ if $_ > 1 }; @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 9 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=(for @i { a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=1,2,3; my @p=(a => $_ for @i); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2 3]"｣;
is (do { my @o; my @i=[1],[2]; my @p=@i.map({ a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 [2]]"｣;
is (do { my @o; my @i=[1],[2]; my @p=@i.map({ my $x := $_; -> { $x = 5 } }); @p[0](); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[5 [2]]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ gather { take $_ } }); @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[(1) (2)]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ sub { $_ } }); @i[0]=5; @o.push: (@p[0]()).gist; @o.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ -> $q { $_ + $q } }); @i[0]=5; @o.push: (@p[0](1)).gist; @o.join("|") }).raku,
    Q｢"6"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ $_++; a => $_ }); @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 3]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ my $p = a => $_; $_++; $p }); @o.push: (@i).gist; @p[0].value = 9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 3]|[9 3]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ given 5 { a => $_ } }); @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[1 2]|[a => 5 a => 5]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ do given 5 -> $q { a => $_ } }); @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[1 2]|[a => 1 a => 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ => 1 }); a => $_ }); @p[1].value=7; @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[1 7]|[a => 1 a => 7]"｣;
is (do { my @o; my @i=1,2; sub f(\x) { x++ } ; my @p=@i.map({ f($_) }); @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[2 3]|[1 2]"｣;
is (do { my @o; my @i=1,2; sub f($x is rw) { $x++ } ; my @p=@i.map({ f($_) }); @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[2 3]|[1 2]"｣;
is (do { my @o; my @i=1,2; sub f($x is raw) { a => $x } ; my @p=@i.map({ f($_) }); @p[0].value=8; @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[8 2]|[a => 8 a => 2]"｣;
is (do { my @o; my @i=1,2; class Row16 { method f(\x) { a => x } }; my @p=@i.map({ Row16.f($_) }); @p[0].value=8; @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[8 2]|[a => 8 a => 2]"｣;
is (do { my @o; my @i=1,2; class Row17 { has $.x is rw }; my @p=@i.map({ Row17.new(x => $_) }); @p[0].x=8; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ $_ := 5; a => $_ }); @o.push: (@i).gist; @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[1 2]|[a => 5 a => 5]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ %(a => $_) }); @p[0]<a>=8; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ [$_] }); @p[0][0]=8; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ a => $_ }); @i = 5,6; @o.push: (@p).gist; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[a => 1 a => 2]|[5 6]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ a => $_ }); @i.shift; @p[1].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9]"｣;
is (do { my @o; my Int @i=1,2; my @p=@i.map({ a => $_ }); @p[1].value=9; @o.push: (@i).gist; @o.push: (@i.^name).gist; @o.join("|") }).raku,
    Q｢"[1 9]|Array[Int]"｣;
is (do { my @o; my @i[2]=1,2; my @p=@i.map({ a => $_ }); @p[1].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 9]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map: -> $a, $b { $a => $b }; try { @p[0].value=9 }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2,3,4; my @p=@i.map: -> \a, \b { a => b }; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 9 3 4]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map(-> $v is rw { $v++; a => $v }); @o.push: (@i).gist; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 3]|[9 3]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map(-> Int $v is rw { a => $v }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map(-> $v is raw { -> { $v++ } }); @p[0](); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map(* => 5); @o.push: (@p).gist; @o.join("|") }).raku,
    Q｢"[1 => 5 2 => 5]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ ($_,).Slip }); @p[0]=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i; @i[2]=1; my @p=@i.map({ a => $_ }); @o.push: (@p).gist; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[a => (Any) a => (Any) a => 1]|[9 (Any) 1]"｣;
is (do { my @o; my @i=1,2; my @p=@i>>.map({ a => $_ }); @o.push: (@p).gist; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[(a => 1) (a => 2)]|[1 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ last if $_ == 2; a => $_ }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ do { a => $_ } }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ if 1 { a => $_ } }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ try { a => $_ } }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.flatmap({ a => $_ }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map: &fn; sub fn($_) { a => $_ }; try {@p[0].value=9}; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map: sub (\v) { a => v }; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=map { a => $_ }, @i; @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my $i=[1,2]; my @p=$i.map({ a => $_ }); @p[0].value=9; @o.push: ($i).gist; @o.join("|") }).raku,
    Q｢"[9 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ a => $_ }).grep({ .value > 1 }); @p[0].value=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1 9]"｣;
is (do { my @o; my @i=1,2; my @p; for @i.map({ a => $_ }) { .value = 7 }; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[7 7]"｣;
is (do { my @o; my @i=1,2; .value++ for @i.map({ a => $_ }); @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[2 3]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ a => $_ }); my @q=@i.map({ b => $_ }); @p[0].value=4; @o.push: (@q).gist; @o.join("|") }).raku,
    Q｢"[b => 4 b => 2]"｣;
is (do { my @o; my @i=1,2; my @p=@i.map({ a => $_ }); @o.push: (@i.raku).gist; @o.push: (@i.map(* + 1)).gist; @o.push: (@i.sum).gist; my @c=@i; @c[0]=9; @o.push: (@i).gist; @o.join("|") }).raku,
    Q｢"[1, 2]|(2 3)|3|[1 2]"｣;

use Test;

# An array without a shape takes the elements of a shaped one, however it is
# assigned (#24001).
plan 47;

is (do { my @GOT; my @s[2] = 1,2; our @a1 = @s; @a1.push(3); @GOT.push: (@a1).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A2 { has @.x = Array.new(:shape(2), 1, 2) }; my $a = A2.new; $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A3 { has @.x; submethod BUILD(:@!x) {} }; my @s[2] = 1,2; my $a = A3.new(x => @s); $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A4 { has @.x; submethod TWEAK { my @s[2] = 1,2; @!x = @s } }; my $a = A4.new; $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; my @s[2] = 1,2; state @a = @s; @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a = @s; @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; class A7 { has @.x }; my @s[2] = 1,2; my $a = A7.new(x => @s); $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A8 { has @.x is rw }; my @s[2] = 1,2; my $a = A8.new; $a.x = @s; $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A9 { has @.x; method s(@s) { @!x = @s } }; my @s[2] = 1,2; my $a = A9.new; $a.s(@s); $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; my @s[2] = 1,2; my %h; %h<a> = @s; @GOT.push: (%h<a>.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a; { @a = @s }(); @a.push(3); @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a; my &f = { @a = @s }; f(); @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; my @s[2;2] = (1,2),(3,4); my @a = @s; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; my @s[2;2] = (1,2),(3,4); our @a14 = @s; @GOT.push: (@a14).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; class A15 { has @.x }; my @s[2;2] = (1,2),(3,4); @GOT.push: (A15.new(x => @s).x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; class A16 { has @.x; submethod BUILD(:@!x) {} }; my @s[2;2] = (1,2),(3,4); @GOT.push: (A16.new(x => @s).x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; class A17 { has @.x; method s(@s) { @!x = @s } }; my @s[2;2] = (1,2),(3,4); my $a = A17.new; $a.s(@s); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; class A18 { has @.x[2] }; my @s[2] = 1,2; my $a = A18.new(x => @s); @GOT.push: ($a.x.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; class A19 { has @.x[2]; submethod BUILD(:@!x) {} }; my @s[2] = 1,2; my $a = A19.new(x => @s); @GOT.push: ($a.x.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; class A20 { has @.x[2]; method s(@s) { @!x = @s } }; my @s[2] = 1,2; my $a = A20.new; $a.s(@s); @GOT.push: ($a.x.shape, $a.x).gist; @GOT.join("|") }).raku,
    Q｢"((2) [1 2])"｣;
is (do { my @GOT; my @s[2] = 1,2; my $y; $y = @s; @GOT.push: ($y.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a := @s; @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; my @s[2] = 1,2; my ($p, @a) = 5, @s; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[[1 2]]"｣;
is (do { my @GOT; my @s[2] = 1,2; my (@a) := (@s,); @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a = 9; @a = @s; @s[0] = 7; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @GOT; my int @s[2] = 1,2; class A27 { has @.x; method s(@s) { @!x = @s } }; my $a = A27.new; $a.s(@s); $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; my Int @s[2] = 1,2; our @a28 = @s; @a28.push("x"); @GOT.push: (@a28).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 x]"｣;
is (do { my @GOT; my @s[2]; our @a29 = @s; @GOT.push: (@a29).gist; @GOT.join("|") }).raku,
    Q｢"[(Any) (Any)]"｣;
is (do { my @GOT; class A30 { has @.x; submethod BUILD(:@x) { @!x = @x } }; my @s[2] = 1,2; my $a = A30.new(x => @s); $a.x.push(3); @GOT.push: ($a.x).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; my @s[2] = 1,2; my %h = a => @s; @GOT.push: (%h<a>.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; my @s[2] = 1,2; my @a = 0; @a[0] = @s; @GOT.push: (@a[0].shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; class A33 { has @.x; submethod BUILD(:@!x) {} }; my @s = 1,2; my $a = A33.new(x => @s); $a.x.push(3); @GOT.push: (@s).gist; @GOT.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @GOT; my @a = Array.new(:shape(2), 1, 2); @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; state @a[2] = 1,2; @GOT.push: (@a.shape, @a).gist; @GOT.join("|") }).raku,
    Q｢"((2) [1 2])"｣;
is (do { my @GOT; state @a[2]; @a[0] = 3; @GOT.push: (@a.shape, @a).gist; @GOT.join("|") }).raku,
    Q｢"((2) [3 (Any)])"｣;
is (do { my @GOT; my @s[2]=1,2; state @a[2] = @s; @GOT.push: (@a.shape, @a).gist; @GOT.join("|") }).raku,
    Q｢"((2) [1 2])"｣;
is (do { my @GOT; role R40 { has @.x = Array.new(:shape(2), 1, 2) }; class C40 does R40 {}; @GOT.push: (C40.new.x.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; state @a = Array.new(:shape(2), 1, 2); @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; my Int @a = Array.new(:shape(2), 1, 2); @GOT.push: (@a.raku).gist; @GOT.join("|") }).raku,
    Q｢"Array[Int].new(1, 2)"｣;
is (do { my @GOT; my @s[2]=1,2; my $x := @s[0]; my @a = @s; $x = 9; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2]"｣;
is (do { my @GOT; my @s[2;2]=(1,2),(3,4); my $x := @s[0;0]; my @a = @s; $x = 9; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3 4]"｣;
is (do { my @GOT; my @a[2] = Array.new(:shape(2), 1, 2); @GOT.push: (@a.shape, @a).gist; @GOT.join("|") }).raku,
    Q｢"((2) [1 2])"｣;
is (do { my @GOT; my $a = Array.new(:shape(2), 1, 2); @GOT.push: ($a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; my @a := Array.new(:shape(2), 1, 2); @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(2)"｣;
is (do { my @GOT; our @a48 = Array.new(:shape(2;2)); @GOT.push: (@a48).gist; @GOT.join("|") }).raku,
    Q｢"[(Any) (Any) (Any) (Any)]"｣;
is (do { my @GOT; my @a; for ^2 { @a = Array.new(:shape(2), 1, 2) }; @GOT.push: (@a.shape).gist; @GOT.join("|") }).raku,
    Q｢"(*)"｣;
is (do { my @GOT; my @a = Array.new(:shape(2)); @a.push(1); @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[(Any) (Any) 1]"｣;

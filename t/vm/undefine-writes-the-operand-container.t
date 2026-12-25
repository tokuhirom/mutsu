use Test;

# `undefine EXPR` writes the container the operand answers (#24002).
plan 23;

is (do { my @GOT; my $v = 5; sub l1() is rw { $v }; undefine l1(); @GOT.push: ($v).gist; @GOT.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @GOT; my @v = 5,6; sub l2() is rw { @v }; undefine l2(); @GOT.push: (@v).gist; @GOT.join("|") }).raku,
    Q｢"[]"｣;
is (do { my @GOT; my %v = a=>1; sub l3() is rw { %v }; undefine l3(); @GOT.push: (%v).gist; @GOT.join("|") }).raku,
    Q｢"\{}"｣;
is (do { my @GOT; class C4 { has $.x is rw = 4 }; my $o = C4.new; undefine $o.x; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @GOT; class C5 { has @.x = 4,5 }; my $o = C5.new; undefine $o.x; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"[]"｣;
is (do { my @GOT; class C6 { has %.x = a=>5 }; my $o = C6.new; undefine $o.x; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"\{}"｣;
is (do { my @GOT; sub l7() { 5 }; try undefine l7(); @GOT.push: ($!.message).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (5)"｣;
is (do { my @GOT; class C8 { has $.x = 4 }; my $o = C8.new; try undefine $o.x; @GOT.push: ($!.message).gist; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (4)|4"｣;
is (do { my @GOT; my Int $v = 5; sub l9() is rw { $v }; undefine l9(); @GOT.push: ($v).gist; @GOT.join("|") }).raku,
    Q｢"(Int)"｣;
is (do { my @GOT; class C10 { has Int $.x is rw = 4 }; my $o = C10.new; undefine $o.x; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"(Int)"｣;
is (do { my @GOT; my $v = [1,2]; sub l11() is rw { $v }; undefine l11(); @GOT.push: ($v).gist; @GOT.join("|") }).raku,
    Q｢"()"｣;
is (do { my @GOT; my @a = 1,2; undefine @a.first(* > 1); @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[1 (Any)]"｣;
is (do { my @GOT; my @a = 1,2; undefine @a.head; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"[(Any) 2]"｣;
is (do { my @GOT; my %h = a=>1; undefine %h.values[0]; @GOT.push: (%h).gist; @GOT.join("|") }).raku,
    Q｢"\{a => (Any)}"｣;
is (do { my @GOT; my $a = 1; my $b = 2; undefine ($a, $b)[1]; @GOT.push: ($b).gist; @GOT.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @GOT; my $a = 1; my $b = 2; undefine (True ?? $a !! $b); @GOT.push: ($a, $b).gist; @GOT.join("|") }).raku,
    Q｢"((Any) 2)"｣;
is (do { my @GOT; try undefine 5; @GOT.push: ($!.message).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (5)"｣;
is (do { my @GOT; try undefine (1,2); @GOT.push: ($!.message).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (1)"｣;
is (do { my @GOT; my $v is default(7) = 5; sub l20() is rw { $v }; undefine l20(); @GOT.push: ($v).gist; @GOT.join("|") }).raku,
    Q｢"7"｣;
is (do { my @GOT; my $o = 5; my &f = -> { $o } ; try undefine f(); @GOT.push: ($o).gist; @GOT.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @GOT; my $s = "abc"; try undefine $s.uc; @GOT.push: ($!.message).gist; @GOT.push: ($s).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Str (ABC)|abc"｣;
is (do { my @GOT; my $p = a => (my $x = 5); undefine $p.value; @GOT.push: ($x).gist; @GOT.join("|") }).raku,
    Q｢"(Any)"｣;
is (do { my @GOT; class C24 { has @.x = 4,5; method y { @!x } }; my $o = C24.new; undefine $o.y; @GOT.push: ($o.x).gist; @GOT.join("|") }).raku,
    Q｢"[]"｣;

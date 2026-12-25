use Test;

# An element bound to a bare value refuses a store whatever expression reaches it.
class C { has @.a; has %.h; has $.s is rw; method w($v) { @!a[0] = $v } }
plan 16;

is (do { my @GOT; my @a=1,2; @a[0] := 5; try @a[0]=6; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); my \z = $y.a; z[0] := 5; try z[0]=6; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); my \z = $y.a; z[0] := 5; try $y.a[0]=6; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); $y.a[0] := 5; try $y.w(6); @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my $y=C.new(h=>{a=>1}); $y.h<a> := 5; try $y.h<a>=6; @GOT.push: ($!.message).gist; @GOT.push: ($y.h).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|\{a => 5}"｣;
is (do { my @GOT; my @a=1,2; my @b := @a; @a[0] := 5; try @b[0]=6; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my @a=1,2; @a[0] := 5; sub f(@q) { @q[0] = 6 }; try f(@a); @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my @a=1,2; @a[0] := 5; my $r = [@a,]; sub g { @a }; try g()[0] = 6; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my @a=1,2; @a[0] := 5; my $y=C.new; $y.s = @a; try $y.s[0] = 6; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[5 2]"｣;
is (do { my @GOT; my %a=a=>1; %a<a> := 5; sub g { %a }; try g()<a> = 6; @GOT.push: ($!.message).gist; @GOT.push: (%a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|\{a => 5}"｣;
is (do { my @GOT; my @a=1,2; @a[0] := 5; try @a[0]++; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot resolve caller postfix:<++>(Int:D); the following candidates\nmatch the type but require mutable arguments:\n    (Mu:D \$a is rw)\n    (Int:D \$a is rw --> Int:D)\n    (int \$a is rw --> int)\n    (uint \$a is rw --> uint)\n    (num \$a is rw --> num)\n\nThe following do not match for other reasons:\n    (Bool:D \$a is rw)\n    (Bool:U \$a is rw --> Bool::False)\n    (Mu:U \$a is rw)\n    (Num:D \$a is rw)\n    (Num:U \$a is rw --> 0e0)|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); $y.a[0] := 5; try $y.a[0]++; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot resolve caller postfix:<++>(Int:D); the following candidates\nmatch the type but require mutable arguments:\n    (Mu:D \$a is rw)\n    (Int:D \$a is rw --> Int:D)\n    (int \$a is rw --> int)\n    (uint \$a is rw --> uint)\n    (num \$a is rw --> num)\n\nThe following do not match for other reasons:\n    (Bool:D \$a is rw)\n    (Bool:U \$a is rw --> Bool::False)\n    (Mu:U \$a is rw)\n    (Num:D \$a is rw)\n    (Num:U \$a is rw --> 0e0)|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); $y.a[0] := 5; try $y.a[0]+=2; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot modify an immutable Int (5)|[5 2]"｣;
is (do { my @GOT; my $y=C.new(a=>[1,2]); $y.a[0] := 5; try $y.a = 3,4; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"[3 4]"｣;
is (do { my @GOT; my $y=C.new(a=>[[1,2],]); $y.a[0][0] := 5; try $y.a[0][0] = 3; @GOT.push: ($!.message).gist; @GOT.push: ($y.a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[[5 2]]"｣;
is (do { my @GOT; my @a=[1,2],; @a[0][0] := 5; try @a[0][0] = 3; @GOT.push: ($!.message).gist; @GOT.push: (@a).gist; @GOT.join("|") }).raku,
    Q｢"Cannot assign to an immutable value|[[5 2]]"｣;

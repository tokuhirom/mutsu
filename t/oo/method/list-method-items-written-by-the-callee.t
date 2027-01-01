use Test;

plan 82;

# A routine that writes the items of `f(@a.unique)` writes the elements of the array.

is do { my @a=1,2,3; sub f(\p) { p[0]++ }; f(@a.rotate); (@a).gist }, '[1 3 3]',
    'my @a=1,2,3; sub f(p) { p[0]++ }; f(@a.rotate)';
is do { my @a=1,2,3; sub f(\p) { p[0]++ }; f(@a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(p) { p[0]++ }; f(@a.unique)';
is do { my @a=1,2,3; sub f($p) { $p[0]++ }; f(@a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f($p) { $p[0]++ }; f(@a.unique)';
is do { my @a=1,2,3; sub f($p) { $_++ for $p.list }; f(@a.squish); (@a).gist }, '[2 2 4]',
    'my @a=1,2,3; sub f($p) { $_++ for $p.list }; f(@a.squish)';
is do { my @a=1,2,3; sub f(@p) { $_++ for @p }; f(@a.repeated); (@a).gist }, '[1 2 3]',
    'my @a=1,2,3; sub f(@p) { $_++ for @p }; f(@a.repeated)';
is do { my @a=1,2,3,1; sub f(@p) { $_++ for @p }; f(@a.repeated); (@a).gist }, '[1 2 3 2]',
    'my @a=1,2,3,1; sub f(@p) { $_++ for @p }; f(@a.repeated)';
is do { my @a=1,2,3; my &f = -> @p { @p[0]++ }; f(@a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; my &f = -> @p { @p[0]++ }; f(@a.unique)';
is do { my @a=1,2,3; my $f = -> @p { @p[0]++ }; $f(@a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; my $f = -> @p { @p[0]++ }; $f(@a.unique)';
is do { my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.unique)';
is do { my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.rotate); (@a).gist }, '[1 3 3]',
    'my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.rotate)';
is do { my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.reverse); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; my class C { method f(@p) { @p[0]++ } }; C.f(@a.reverse)';
is do { my @a=1,2,3; sub f(:@p) { @p[0]++ }; f(p => @a.unique); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(:@p) { @p[0]++ }; f(p => @a.unique)';
is do { my @a=1,2,3; sub f(:@p) { @p[0]++ }; f(:p(@a.reverse)); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; sub f(:@p) { @p[0]++ }; f(:p(@a.reverse))';
is do { my @a=1,2,3; sub f(@p) { @p.map({ $_++ }).eager }; f(@a.rotate); (@a).gist }, '[2 3 4]',
    'my @a=1,2,3; sub f(@p) { @p.map({ $_++ }).eager }; f(@a.rotate)';
is do { my @a=1,2,3; sub f(@p) { @p.raku }; (f(@a.unique)).gist }, '(1, 2, 3)',
    'my @a=1,2,3; sub f(@p) { @p.raku }';
is do { my @a=1,2,3; sub f(@p) { @p.^name }; join("", (f(@a.unique), f(@a.rotate), f(@a.reverse), f(@a.squish),).map(*.gist)) }, 'ListListListList',
    'my @a=1,2,3; sub f(@p) { @p.^name }';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.unique(:as(*.abs))); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.unique(:as(*.abs)))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.rotate(2)); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.rotate(2))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.rotate.reverse); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.rotate.reverse)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.reverse.rotate); (@a).gist }, '[1 3 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.reverse.rotate)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.grep(* > 1).rotate); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.grep(* > 1).rotate)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(unique(@a)); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(unique(@a))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(reverse(@a)); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(reverse(@a))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(reverse @a); (@a).gist }, '[1 2 4]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(reverse @a)';
is do { my @a=1,2,3; sub f(@p) { @p[0].value++ }; f(@a.pairs); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0].value++ }; f(@a.pairs)';
is do { my @a=1,2,3; sub f(@p) { @p[1]++ }; f(@a.kv); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[1]++ }; f(@a.kv)';
is do { my @a=1,2,3; sub f(@p) { @p[0][0]++ }; f(@a.rotor(2)); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0][0]++ }; f(@a.rotor(2))';
is do { my @a=1,2,3; sub f(@p) { @p[0][0]++ }; f(@a.batch(2)); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0][0]++ }; f(@a.batch(2))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.map({ $_ })); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.map({ $_ }))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f((@a.unique)); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f((@a.unique))';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f([@a.unique]); (@a).gist }, '[1 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f([@a.unique])';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.Seq); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.Seq)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.Slip); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.Slip)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.eager); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.eager)';
is do { my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.toggle(* < 3)); (@a).gist }, '[2 2 3]',
    'my @a=1,2,3; sub f(@p) { @p[0]++ }; f(@a.toggle(* < 3))';
is do { my $a=[1,2,3]; sub f(@p) { @p[0]++ }; f($a.unique); ($a).gist }, '[2 2 3]',
    'my $a=[1,2,3]; sub f(@p) { @p[0]++ }; f($a.unique)';
is do { my $a=[1,2,3]; sub f(@p) { @p[0]++ }; f($a.reverse); ($a).gist }, '[1 2 4]',
    'my $a=[1,2,3]; sub f(@p) { @p[0]++ }; f($a.reverse)';
is do { my %h = a=>1; sub f(@p) { @p[0]++ }; f(%h.values); (%h).gist }, '{a => 2}',
    'my %h = a=>1; sub f(@p) { @p[0]++ }; f(%h.values)';
is do { my %h = a=>1; sub f(@p) { @p[0]++ }; f(%h.values.reverse); (%h).gist }, '{a => 2}',
    'my %h = a=>1; sub f(@p) { @p[0]++ }; f(%h.values.reverse)';
is do { sub f(@p) { @p[0]++ }; my @a=1,2; my @b=3,4; f((@a, @b).flat); (@a).gist }, '[2 2]',
    'sub f(@p) { @p[0]++ }; my @a=1,2; my @b=3,4; f((@a, @b).flat)';
is do { sub f(@p) { @p }; my @a=1,2; my $x = f(@a.map({ $_ + 1 })); ($x).gist }, '(2 3)',
    'sub f(@p) { @p }; my @a=1,2; my $x = f(@a.map({ $_ + 1 }))';
is do { sub f(@p) { @p.elems }; my @a=1,2; join("", (f(@a.map({ $_ + 1 })), f(@a.map({ $_ })), f(@a.combinations), f(@a.permutations),).map(*.gist)) }, '2242',
    'sub f(@p) { @p.elems }; my @a=1,2';
is do { sub f(Int $n) { $n }; my @a=1,2; join("", (f(@a.elems), f(@a.sum), f(@a.rotate[0]), f(@a.unique.elems),).map(*.gist)) }, '2322',
    'sub f(Int $n) { $n }; my @a=1,2';
is do { sub f(Int @p) { @p[0] }; my Int @a=1,2; (f(@a)).gist }, '1',
    'sub f(Int @p) { @p[0] }; my Int @a=1,2';
is do { sub f(Positional $p) { $p.^name }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.rotor(1)), f(@a.combinations),).map(*.gist)) }, 'ListListListList',
    'sub f(Positional $p) { $p.^name }; my @a=1,2';
is do { sub f(Seq $p) { $p.^name }; my @a=1,2; join("", (f(@a.unique), f(@a.rotor(1)), f(@a.map({$_})), f(@a.combinations), f(@a.squish),).map(*.gist)) }, 'SeqSeqSeqSeqSeq',
    'sub f(Seq $p) { $p.^name }; my @a=1,2';
is do { sub f($p) { $p.WHAT.raku }; my @a=1,2; join("", (f(@a.unique), f(@a.lazy), f(@a.rotate), f(@a.Slip), f(@a.toggle(*>0)), f(@a.pick(2)), f(@a.roll(2)), f(@a.List),).map(*.gist)) }, 'SeqSeqSeqSlipSeqSeqSeqList',
    'sub f($p) { $p.WHAT.raku }; my @a=1,2';
is do { sub f(+@p) { @p.raku }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.Slip), f(@a.rotor(1)),).map(*.gist)) }, '(1, 2)(2, 1)[1, 2]((1,), (2,))',
    'sub f(+@p) { @p.raku }; my @a=1,2';
is do { sub f(**@p) { @p.raku }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.Slip), f(@a.rotor(1)),).map(*.gist)) }, '[(1, 2).Seq,][(2, 1).Seq,][1, 2][((1,), (2,)).Seq,]',
    'sub f(**@p) { @p.raku }; my @a=1,2';
is do { sub f(*@p) { @p.raku }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.Slip), f(@a.rotor(1)),).map(*.gist)) }, '[1, 2][2, 1][1, 2][1, 2]',
    'sub f(*@p) { @p.raku }; my @a=1,2';
is do { sub f(+@p) { @p[0]++ }; my @a=1,2; f(@a.unique); f(@a.rotate); f(@a.Slip); (@a).gist }, '[2 3]',
    'sub f(+@p) { @p[0]++ }; my @a=1,2; f(@a.unique); f(@a.rotate); f(@a.Slip)';
is do { sub f(+p) { p[0]++ }; my @a=1,2; f(@a.unique); f(@a.rotate); (@a).gist }, '[2 3]',
    'sub f(+p) { p[0]++ }; my @a=1,2; f(@a.unique); f(@a.rotate)';
is do { sub f($a, $b) { $a + $b }; my @a=1,2; join("", (f(|@a.rotate), f(|@a.reverse), f(|@a.unique),).map(*.gist)) }, '333',
    'sub f($a, $b) { $a + $b }; my @a=1,2';
is do { sub f($a is rw, $b) { $a++ }; my @a=1,2; f(|@a.rotate); (@a).gist }, '[1 3]',
    'sub f($a is rw, $b) { $a++ }; my @a=1,2; f(|@a.rotate)';
is do { sub f(($a, $b)) { $a - $b }; my @a=1,2; join("", (f(@a.rotate), f(@a.unique),).map(*.gist)) }, '1-1',
    'sub f(($a, $b)) { $a - $b }; my @a=1,2';
is do { sub f(($a is rw, $b)) { $a++ }; my @a=1,2; f(@a.rotate); f(@a.unique); (@a).gist }, '[2 3]',
    'sub f(($a is rw, $b)) { $a++ }; my @a=1,2; f(@a.rotate); f(@a.unique)';
is do { multi f(@p where *.elems > 1) { "m" }; multi f(@p) { "o" }; my @a=1,2; join("", (f(@a.unique), f(@a.head(1)),).map(*.gist)) }, 'mo',
    'multi f(@p where *.elems > 1) { "m" }; multi f(@p) { "o" }; my @a=1,2';
is do { multi f(Int) { "i" }; multi f(List) { "l" }; multi f(Seq) { "s" }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.map({$_})), f(@a.sort),).map(*.gist)) }, 'ssss',
    'multi f(Int) { "i" }; multi f(List) { "l" }; multi f(Seq) { "s" }; my @a=1,2';
is do { sub f(@p) { my @c = @p; @c[0] = 9; @c }; my @a=1,2; join("", (f(@a.rotate), @a,).map(*.gist)) }, '[9 1][1 2]',
    'sub f(@p) { my @c = @p; @c[0] = 9; @c }; my @a=1,2';
is do { sub f(@p) { my $c = [@p]; $c[0] = 9; $c }; my @a=1,2; join("", (f(@a.unique), @a,).map(*.gist)) }, '[9 2][1 2]',
    'sub f(@p) { my $c = [@p]; $c[0] = 9; $c }; my @a=1,2';
is do { sub f(@p) { my %h = x => @p; %h<x>[0] = 9; %h }; my @a=1,2; join("", (f(@a.unique), @a,).map(*.gist)) }, '{x => (9 2)}[9 2]',
    'sub f(@p) { my %h = x => @p; %h<x>[0] = 9; %h }; my @a=1,2';
is do { sub f(@p) { @p.map(* + 1).sum + @p.sum }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate),).map(*.gist)) }, '88',
    'sub f(@p) { @p.map(* + 1).sum + @p.sum }; my @a=1,2';
is do { sub f(@p) { @p>>.succ.raku ~ (@p >>+>> 1).raku ~ [+] @p }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate),).map(*.gist)) }, '(2, 3)(2, 3)3(3, 2)(3, 2)3',
    'sub f(@p) { @p>>.succ.raku ~ (@p >>+>> 1).raku ~ [+] @p }; my @a=1,2';
is do { sub f(@p) { @p.join("-") ~ "@p[]" ~ @p.Str }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate),).map(*.gist)) }, '1-21 21 22-12 12 1',
    'sub f(@p) { @p.join("-") ~ "@p[]" ~ @p.Str }; my @a=1,2';
is do { sub f(@p) { @p eqv (1,2).Seq, @p ~~ (1,2), @p.List eqv (1,2) }; my @a=1,2; join("", (f(@a.unique.List), f(@a.unique),).map(*.gist)) }, '(False True True)(False True True)',
    'sub f(@p) { @p eqv (1,2).Seq, @p ~~ (1,2), @p.List eqv (1,2) }; my @a=1,2';
is do { sub f(@p) { @p[0].VAR.^name }; my @a=1,2; join("", (f(@a.unique), f(@a.rotate), f(@a.map({ $_ })), f(@a.reverse),).map(*.gist)) }, 'ScalarScalarScalarScalar',
    'sub f(@p) { @p[0].VAR.^name }; my @a=1,2';
is do { sub f(@p) { @p.Bag, @p.Set, @p.sort, @p.max, @p.minmax }; my @a=2,1; (f(@a.unique.List)).gist }, '(Bag(1 2) Set(1 2) (1 2) 2 1..2)',
    'sub f(@p) { @p.Bag, @p.Set, @p.sort, @p.max, @p.minmax }; my @a=2,1';
is do { my @a; @a[2] = 1; sub f(@p) { @p[0] = 5 }; f(@a.rotate); (@a.raku).gist }, '[Any, 5, 1]',
    'my @a; @a[2] = 1; sub f(@p) { @p[0] = 5 }; f(@a.rotate)';
is do { my int @a = 1,2; sub f(@p) { @p[0] }; join("", (f(@a.rotate), f(@a.unique), f(@a.reverse),).map(*.gist)) }, '212',
    'my int @a = 1,2; sub f(@p) { @p[0] }';
is do { my @a = 1..Inf; sub f(@p) { @p[2] }; join("", (f(@a.map({ $_ })), f(@a.unique), f(@a.rotor(2)),).map(*.gist)) }, '33(5 6)',
    'my @a = 1..Inf; sub f(@p) { @p[2] }';
is do { my @a = lazy 1..5; sub f(@p) { @p[2] }; join("", (f(@a.unique), f(@a.lazy),).map(*.gist)) }, '33',
    'my @a = lazy 1..5; sub f(@p) { @p[2] }';
is do { my class C { method f(:@p, *%h) { @p[0] = 7 } }; my @a = 1,2; C.f(p => @a.unique); C.f(:p(@a.rotate)); (@a).gist }, '[7 7]',
    'my class C { method f(:@p, *%h) { @p[0] = 7 } }; my @a = 1,2; C.f(p => @a.unique); C.f(:p(@a.rotate))';
is do { my class C { method f($p is rw) { $p = 7 } }; my @a = 1,2; C.f(@a.values[0]); C.f(@a.rotate[0]); C.f(@a.unique.head); (@a).gist }, '[7 7]',
    'my class C { method f($p is rw) { $p = 7 } }; my @a = 1,2; C.f(@a.values[0]); C.f(@a.rotate[0]); C.f(@a.unique.head)';
is do { my @a = [1,2],[3,4]; sub f(@p) { @p[0][0] = 9; @p[1] = 8 }; f(@a.rotate); (@a).gist }, '[8 [9 4]]',
    'my @a = [1,2],[3,4]; sub f(@p) { @p[0][0] = 9; @p[1] = 8 }; f(@a.rotate)';
is do { my @a = 3,1; sub f(&c, @p) { c(@p) }; f({ .[0]++ }, @a.unique); f(-> @q { @q[0]++ }, @a.rotate); (@a).gist }, '[4 2]',
    'my @a = 3,1; sub f(&c, @p) { c(@p) }; f({ .[0]++ }, @a.unique); f(-> @q { @q[0]++ }, @a.rotate)';
is do { my @a = 3,1; { .[0]++ }(@a.unique); -> @q { @q[0]++ }(@a.rotate); (@a).gist }, '[4 2]',
    'my @a = 3,1; { .[0]++ }(@a.unique); -> @q { @q[0]++ }(@a.rotate)';
is do { my @a = 3,1; sub infix:<zz>(@l, $r) { @l[0] = $r }; @a.unique zz 5; (@a).gist }, '[5 1]',
    'my @a = 3,1; sub infix:<zz>(@l, $r) { @l[0] = $r }; @a.unique zz 5';
is do { my @a = 3,1; sub prefix:<zz>(@l) { @l[0] = 5 }; zz @a.unique; (@a).gist }, '[5 1]',
    'my @a = 3,1; sub prefix:<zz>(@l) { @l[0] = 5 }; zz @a.unique';
is do { my @a = 3,1; my method m(@l) { @l[0] = 5 }; 1.&m(@a.unique); (@a).gist }, '[5 1]',
    'my @a = 3,1; my method m(@l) { @l[0] = 5 }; 1.&m(@a.unique)';
is do { my @a = 3,1; sub f(@l) { @l[0] = 5 }; @a.unique.&f; (@a).gist }, '[5 1]',
    'my @a = 3,1; sub f(@l) { @l[0] = 5 }; @a.unique.&f';
is do { my @a = 3,1; my class C { method m { self[0] = 5 } }; sub f(@l) { @l[0] = 5 }; f @a.unique; (@a).gist }, '[5 1]',
    'my @a = 3,1; my class C { method m { self[0] = 5 } }; sub f(@l) { @l[0] = 5 }; f @a.unique';
is do { my @a = 3,1; sub f(@l) { @l[0] = 5 }; @a.unique ==> f; (@a).gist }, '[5 1]',
    'my @a = 3,1; sub f(@l) { @l[0] = 5 }; @a.unique ==> f';

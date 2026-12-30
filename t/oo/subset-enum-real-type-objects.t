use Test;

# Subsets of enums, code signatures and the types of typed arrays.
# Each expected text is what Rakudo prints.

plan 166;

is do { (&say.^name).gist }, 'Sub',
    'say &say.^name';
is do { (&abs.^name).gist }, 'Sub+{is-pure}',
    'say &abs.^name';
is do { (&infix:<+>.is_dispatcher).gist }, 'True',
    'say &infix:<+>.is_dispatcher';
is do { (&infix:<~>.is_dispatcher).gist }, 'True',
    'say &infix:<~>.is_dispatcher';
is do { (&say.is_dispatcher).gist }, 'True',
    'say &say.is_dispatcher';
is do { (&prefix:<->.is_dispatcher).gist }, 'True',
    'say &prefix:<->.is_dispatcher';
is do { ((&abs ∘ &abs).^name).gist }, 'Block+{FakeSignature[Int,Int,Mu]}',
    'say (&abs ∘ &abs).^name';
is do { my Int @a; (@a.^parents.raku).gist }, '(Array, List)',
    'my Int @a; say @a.^parents.raku';
is do { my Int @a; (@a.^mro.raku).gist }, '(Array[Int], Array, List, Cool, Any, Mu)',
    'my Int @a; say @a.^mro.raku';
is do { my Int %h; (%h.^parents.raku).gist }, '(Hash, Map)',
    'my Int %h; say %h.^parents.raku';
is do { my Int %h; (%h.^mro.raku).gist }, '(Hash[Int], Hash, Map, Cool, Any, Mu)',
    'my Int %h; say %h.^mro.raku';
is do { (Array[Int].^parents.raku).gist }, '(Array, List)',
    'say Array[Int].^parents.raku';
is do { ([].^parents.raku).gist }, '(List,)',
    'say [].^parents.raku';
is do { ({a=>1}.^parents.raku).gist }, '(Map,)',
    'say {a=>1}.^parents.raku';
is do { my sub f {}; my role R {}; my $g = &f but R; ($g.^parents.raku).gist }, '(Sub, Routine, Block, Code)',
    'sub f {}; role R {}; my $g = &f but R; say $g.^parents.raku';
is do { my class A {}; my class B is A {}; my role R {}; ((B.new but R).^parents.raku).gist }, '(B, A)',
    'class A {}; class B is A {}; role R {}; say (B.new but R).^parents.raku';
is do { my class A {}; my class B is A {}; (B.^parents.raku).gist }, '(A,)',
    'class A {}; class B is A {}; say B.^parents.raku';
is do { (5.^parents.raku).gist }, '()',
    'say 5.^parents.raku';
is do { ((5 but "x").^parents.raku).gist }, '(Int,)',
    'say (5 but "x").^parents.raku';
is do { my enum E <a b>; my subset S of E; (S ~~ E).gist }, 'True',
    'my enum E <a b>; my subset S of E; say S ~~ E';
is do { my enum E <a b>; my subset S of E; (S ~~ Int).gist }, 'True',
    'my enum E <a b>; my subset S of E; say S ~~ Int';
is do { my subset S of Int; (S ~~ Int).gist }, 'True',
    'my subset S of Int; say S ~~ Int';
is do { my subset S of Int; (Int ~~ S).gist }, 'True',
    'my subset S of Int; say Int ~~ S';
is do { my enum E <a b>; ((a .. 3).raku).gist }, 'E::a..3',
    'my enum E <a b>; say (a .. 3).raku';
is do { my enum E <a b>; (a.fmt("%d")).gist }, '0',
    'my enum E <a b>; say a.fmt("%d")';
is do { my class C {}; ((C .. 3).raku).gist }, 'C..3',
    'class C {}; say (C .. 3).raku';
is do { my class C {}; ((3 .. C).raku).gist }, '3..C',
    'my class C {}; say (3 .. C).raku';
is do { my subset S of Str; ((S .. "a").raku).gist }, 'S.."a"',
    'my subset S of Str; say (S .. "a").raku';
is do { my subset S of Int; (("a" .. S).raku).gist }, '"a"..S',
    'my subset S of Int; say ("a" .. S).raku';
is do { ((Str .. 3).raku).gist }, 'Str..3',
    'say (Str .. 3).raku';
is do { ((Any .. 3).raku).gist }, 'Any..3',
    'say (Any .. 3).raku';
is do { ((Cool .. 3).raku).gist }, 'Cool..3',
    'say (Cool .. 3).raku';
is do { ((Date .. 3).raku).gist }, 'Date..3',
    'say (Date .. 3).raku';
is do { my enum E <a b>; my subset S of E; my subset T of S; (T ~~ E, T ~~ S, S ~~ T, E ~~ T).gist }, '(True True True True)',
    'my enum E <a b>; my subset S of E; my subset T of S; say T ~~ E, T ~~ S, S ~~ T, E ~~ T';
is do { my enum E <a b>; my subset S of E where a; (S ~~ E).gist }, 'True',
    'my enum E <a b>; my subset S of E where a; say S ~~ E';
is do { my role R {}; my subset S of R; (S ~~ R).gist }, 'True',
    'role R {}; my subset S of R; say S ~~ R';
is do { my subset S of Numeric; (S ~~ Numeric).gist }, 'True',
    'my subset S of Numeric; say S ~~ Numeric';
is do { my enum E <a b>; my subset S of E; my multi f(E $x) { "e" }; my multi f($x) { "any" }; (f(S)).gist }, 'e',
    'my enum E <a b>; my subset S of E; multi f(E $x) { "e" }; multi f($x) { "any" }; say f(S)';
is do { ((sub (::T $a) {}).signature.params[0].type.raku).gist }, 'Any',
    'say (sub (::T $a) {}).signature.params[0].type.raku';
is do { ((sub (::T $a) {}).signature.raku).gist }, ':(::T  $a)',
    'say (sub (::T $a) {}).signature.raku';
is do { ((sub (+a) {}).signature.raku).gist }, ':(+a)',
    'say (sub (+a) {}).signature.raku';
is do { ((sub (+a) {}).signature.params[0].raku).gist }, '+a',
    'say (sub (+a) {}).signature.params[0].raku';
is do { ((sub (Any $a) {}).signature.gist).gist }, '($a)',
    'say (sub (Any $a) {}).signature.gist';
is do { ((sub (Any:D $a) {}).signature.gist).gist }, '(Any:D $a)',
    'say (sub (Any:D $a) {}).signature.gist';
is do { ((sub (Any:_ $a) {}).signature.raku).gist }, ':($a)',
    'say (sub (Any:_ $a) {}).signature.raku';
is do { ((sub (Any:_ $a) {}).signature.params[0].raku).gist }, '$a',
    'say (sub (Any:_ $a) {}).signature.params[0].raku';
is do { ((sub (Int:_ $a) {}).signature.gist).gist }, '(Int $a)',
    'say (sub (Int:_ $a) {}).signature.gist';
is do { ((sub (Int:_ $a) {}).signature.params[0].modifier.raku).gist }, '""',
    'say (sub (Int:_ $a) {}).signature.params[0].modifier.raku';
is do { (:(Int:_ $a).params[0].modifier.raku).gist }, '""',
    'say :(Int:_ $a).params[0].modifier.raku';
is do { ((sub (Mu:_ $a) {}).signature.gist).gist }, '(Mu $a)',
    'say (sub (Mu:_ $a) {}).signature.gist';
is do { (:(::T @a).params[0].type.raku).gist }, 'Positional',
    'say :(::T @a).params[0].type.raku';
is do { (:(::T Int $a).params[0].type.raku).gist }, 'Int',
    'say :(::T Int $a).params[0].type.raku';
is do { ({;}.isa(Routine)).gist }, 'False',
    'say {;}.isa(Routine)';
is do { ({;}.isa(Block)).gist }, 'True',
    'say {;}.isa(Block)';
is do { ((&abs ∘ &abs).isa(Block)).gist }, 'True',
    'say (&abs ∘ &abs).isa(Block)';
is do { ((sub (::T $a) {}).signature.params[0].raku).gist }, '::T  $a',
    'say (sub (::T $a) {}).signature.params[0].raku';
is do { my class C is Str {}; ((C .. "z").raku).gist }, 'C.."z"',
    'class C is Str {}; say (C .. "z").raku';
is do { my class C is Date {}; ((C .. Date.new("2020-01-01")).raku).gist }, 'C..Date.new(2020,1,1)',
    'class C is Date {}; say (C .. Date.new("2020-01-01")).raku';
is do { my subset S of Numeric; ((S .. 3).raku).gist }, 'S..3',
    'subset S of Numeric; say (S .. 3).raku';
is do { my enum E (a => "x"); ((E .. 3).raku).gist }, 'E..3',
    'enum E (a => "x"); say (E .. 3).raku';
is do { my enum E <a b>; ((E .. *).raku).gist }, 'E..Inf',
    'enum E <a b>; say (E .. *).raku';
is do { my enum E <a b>; ((a .. b).raku).gist }, 'E::a..E::b',
    'enum E <a b>; say (a .. b).raku';
is do { my enum E <a b>; my subset S of E; my E $x = S; ($x.raku).gist }, 'S',
    'enum E <a b>; subset S of E; my E $x = S; say $x.raku';
is do { my Array[Int] $a .= new; ($a.^mro).gist }, '((Array[Int]) (Array) (List) (Cool) (Any) (Mu))',
    'my Array[Int] $a .= new; say $a.^mro';
is do { (Hash[Int,Str].^mro).gist }, '((Hash[Int,Str]) (Hash) (Map) (Cool) (Any) (Mu))',
    'say Hash[Int,Str].^mro';
is do { (:(&f).ACCEPTS(\(1)), :(&f).ACCEPTS(\(&abs)), :(&f).ACCEPTS(\({;})), :(&f?).ACCEPTS(\())).gist }, '(False True True True)',
    'say :(&f).ACCEPTS(\\(1)), :(&f).ACCEPTS(\\(&abs)), :(&f).ACCEPTS(\\({;})), :(&f?).ACCEPTS(\\())';
is do { (:(+a).raku, :(+a).params[0].name, :(+a).params[0].sigil).gist }, '(:(+a) a \\)',
    'say :(+a).raku, :(+a).params[0].name, :(+a).params[0].sigil';
is do { (:("x").params[0].usage-name.raku, :("x").params[0].name.raku).gist }, '("" "")',
    'say :("x").params[0].usage-name.raku, :("x").params[0].name.raku';
is do { my multi f(Any:_ $a) { }; (&f.candidates[0].signature.raku).gist }, ':($a)',
    'multi f(Any:_ $a) { }; say &f.candidates[0].signature.raku';
is do { my @a=1,2,3; my \r=@a[0,9]; ((r,1).raku).gist }, '((1, Any), 1)',
    'my @a=1,2,3; my \\r=@a[0,9]; say (r,1).raku';
is do { my @a=1,2,3; my \r=@a[0,1]; ((r,1).raku).gist }, '((1, 2), 1)',
    'my @a=1,2,3; my \\r=@a[0,1]; say (r,1).raku';
is do { my @a=1,2,3; my \r=@a[0,1]; (r.raku).gist }, '(1, 2)',
    'my @a=1,2,3; my \\r=@a[0,1]; say r.raku';
is do { my @a=1,2,3; my \r:=@a[0,1]; ((r,1).raku).gist }, '((1, 2), 1)',
    'my @a=1,2,3; my \\r:=@a[0,1]; say (r,1).raku';
is do { my @a=1,2,3; my $r:=@a[0,1]; (($r,1).raku).gist }, '((1, 2), 1)',
    'my @a=1,2,3; my $r:=@a[0,1]; say ($r,1).raku';
is do { my \r=(1,2,3)[0,1]; ((r,1).raku).gist }, '((1, 2), 1)',
    'my \\r=(1,2,3)[0,1]; say (r,1).raku';
is do { my \r=(1,2,3).List; ((r,1).raku).gist }, '((1, 2, 3), 1)',
    'my \\r=(1,2,3).List; say (r,1).raku';
is do { my \r=[1,2,3]; ((r,1).raku).gist }, '([1, 2, 3], 1)',
    'my \\r=[1,2,3]; say (r,1).raku';
is do { my \r={a=>1}; ((r,1).raku).gist }, '({:a(1)}, 1)',
    'my \\r={a=>1}; say (r,1).raku';
is do { my %h=a=>1; my \r=%h<a b>; ((r,1).raku).gist }, '((1, Any), 1)',
    'my %h=a=>1; my \\r=%h<a b>; say (r,1).raku';
is do { my %h=a=>1; my \r=%h{*}; ((r,1).raku).gist }, '((1,), 1)',
    'my %h=a=>1; my \\r=%h{*}; say (r,1).raku';
is do { my %h=a=>1; my \r=%h<a b>:p; ((r,1).raku).gist }, '((:a(1),), 1)',
    'my %h=a=>1; my \\r=%h<a b>:p; say (r,1).raku';
is do { my @a=1,2,3; my \r=@a[0,1]; ([r].elems).gist }, '2',
    'my @a=1,2,3; my \\r=@a[0,1]; say [r].elems';
is do { my @a=1,2,3; my \r=@a[0,1]; my @b=r; (@b.raku).gist }, '[1, 2]',
    'my @a=1,2,3; my \\r=@a[0,1]; my @b=r; say @b.raku';
is do { my @a=1,2,3; my \r=@a[0,1]; r[0]=7; (@a.raku).gist }, '[7, 2, 3]',
    'my @a=1,2,3; my \\r=@a[0,1]; r[0]=7; say @a.raku';
is do { my @a=1,2,3; my \r=@a[0..1]; ((r,1).raku).gist }, '((1, 2), 1)',
    'my @a=1,2,3; my \\r=@a[0..1]; say (r,1).raku';
is do { my @a=1,2,3; my \r=@a.head(2); ((r,1).raku).gist }, '((1, 2).Seq, 1)',
    'my @a=1,2,3; my \\r=@a.head(2); say (r,1).raku';
is do { my @a=1,2,3; my \r=(@a[0,1]=5,6); ((r,1).raku).gist }, '((5, 6), 1)',
    'my @a=1,2,3; my \\r=(@a[0,1]=5,6); say (r,1).raku';
is do { my @a; ((@a[2,1...0]=7).raku).gist }, '(7, Any, Any)',
    'my @a; say (@a[2,1...0]=7).raku';
is do { my @a; ((@a[0,1]=7,8).raku).gist }, '(7, 8)',
    'my @a; say (@a[0,1]=7,8).raku';
is do { my @a; ((@a[0..2]=7,8).raku).gist }, '(7, 8, Any)',
    'my @a; say (@a[0..2]=7,8).raku';
is do { my @a; (@a[2,1...0]=7,8,9); (@a.raku).gist }, '[9, 8, 7]',
    'my @a; (@a[2,1...0]=7,8,9); say @a.raku';
is do { my @a; my $r=(@a[1...0]=7); ($r.raku).gist }, '$(7, Any)',
    'my @a; my $r=(@a[1...0]=7); say $r.raku';
is do { "abc" ~~ /z/; ($/[0,1].raku).gist }, '(Nil, Nil)',
    '"abc" ~~ /z/; say $/[0,1].raku';
is do { "abc" ~~ /z/; ($/<a b>.raku).gist }, '(Nil, Nil)',
    '"abc" ~~ /z/; say $/<a b>.raku';
is do { "abc" ~~ /z/; ($/<a>.raku).gist }, 'Nil',
    '"abc" ~~ /z/; say $/<a>.raku';
is do { "abc" ~~ /z/; ($/[0].raku).gist }, 'Nil',
    '"abc" ~~ /z/; say $/[0].raku';
is do { (Nil<a b>.raku).gist }, '(Nil, Nil)',
    'say Nil<a b>.raku';
is do { (Nil<a>.raku).gist }, 'Nil',
    'say Nil<a>.raku';
is do { my $n = Nil; ($n<a b>.raku).gist }, '(Any, Any)',
    'my $n = Nil; say $n<a b>.raku';
is do { my \n = Nil; (n[0,1].raku).gist }, '(Nil, Nil)',
    'my \\n = Nil; say n[0,1].raku';
is do { my \n = Nil; (n{"a","b"}.raku).gist }, '(Nil, Nil)',
    'my \\n = Nil; say n{"a","b"}.raku';
is do { my \n = Nil; (n[0..1].raku).gist }, '(Nil, Nil)',
    'my \\n = Nil; say n[0..1].raku';
is do { my \n = Nil; (n[*].raku).gist }, '(Nil,)',
    'my \\n = Nil; say n[*].raku';
is do { my \n = Nil; (n{*}.raku).gist }, '()',
    'my \\n = Nil; say n{*}.raku';
is do { my \n = Nil; (n[*-1].raku).gist }, 'Nil',
    'my \\n = Nil; say n[*-1].raku';
is do { my \n = Nil; (n[0;1].raku).gist }, 'Nil',
    'my \\n = Nil; say n[0;1].raku';
is do { my \n = Nil; (n[0,1][0].raku).gist }, 'Nil',
    'my \\n = Nil; say n[0,1][0].raku';
is do { my $n; ($n<a b>.raku).gist }, '(Any, Any)',
    'my $n; say $n<a b>.raku';
is do { my $n = Int; ($n<a b>.raku).gist }, '(Any, Any)',
    'my $n = Int; say $n<a b>.raku';
is do { my grammar G { token TOP { <w>+ }; token w { \w } }; my class A { method TOP($/) { make $<w>.map({ .made }).List }; method w($/) { make ~$/ } }; (G.parse("ab", actions => A).made.raku).gist }, '("a", "b")',
    'grammar G { token TOP { <w>+ }; token w { \\w } }; class A { method TOP($/) { make $<w>.map({ .made }).List }; method w($/) { make ~$/ } }; say G.parse("ab", actions => A).made.raku';
is do { my grammar G { token TOP { <w>+ }; token w { \w } }; my class A { method TOP($/) { make $<w>.map({ .made }) }; method w($/) { make ~$/ } }; (G.parse("ab", actions => A).made.raku).gist }, '("a", "b").Seq',
    'grammar G { token TOP { <w>+ }; token w { \\w } }; class A { method TOP($/) { make $<w>.map({ .made }) }; method w($/) { make ~$/ } }; say G.parse("ab", actions => A).made.raku';
is do { my grammar G { token TOP { <w>+ }; token w { \w } }; my class A { method TOP($/) { make $<w>.map({ .made }).List }; method w($/) { make ~$/ } }; (G.parse("ab", actions => A).raku).gist }, 'Match.new(:orig("ab"), :from(0), :pos(2), :hash(Map.new((:w([Match.new(:orig("ab"), :from(0), :pos(1), :made("a")), Match.new(:orig("ab"), :from(1), :pos(2), :made("b"))])))), :made(("a", "b")))',
    'grammar G { token TOP { <w>+ }; token w { \\w } }; class A { method TOP($/) { make $<w>.map({ .made }).List }; method w($/) { make ~$/ } }; say G.parse("ab", actions => A).raku';
is do { my @a=^12; (@a[10,8...0].raku).gist }, '(10, 8, 6, 4, 2, 0)',
    'my @a=^12; say @a[10,8...0].raku';
is do { my @a=^12; (@a[2,1...0].raku).gist }, '(2, 1, 0)',
    'my @a=^12; say @a[2,1...0].raku';
is do { my @a=^12; (@a[0,2,4...10].raku).gist }, '(0, 2, 4, 6, 8, 10)',
    'my @a=^12; say @a[0,2,4...10].raku';
is do { my %h=a=>1,c=>3,e=>5; (%h{"a","c"..."e"}.raku).gist }, '(1, 3, Any, 5)',
    'my %h=a=>1,c=>3,e=>5; say %h{"a","c"..."e"}.raku';
is do { my @a=^12; (@a[0,2...*].raku).gist }, '(0, 2, 4, 6, 8, 10)',
    'my @a=^12; say @a[0,2...*].raku';
is do { my @a=^12; ((@a[0,2...10]=7).raku).gist }, '(7, Any, Any, Any, Any, Any)',
    'my @a=^12; say (@a[0,2...10]=7).raku';
is do { my @a=^12; (@a[0,1,2 ... 5;*].raku).gist }, '(0, 1, 2, 3, 4, 5)',
    'my @a=^12; say @a[0,1,2 ... 5;*].raku';
is do { my @a=^12; @a[0,2...10] »=» 7; (@a).gist }, '[7 1 7 3 7 5 7 7 7 9 7 11]',
    'my @a=^12; @a[0,2...10] »=» 7; say @a';
is do { my @a=^12; (@a[0,2...10]:exists).gist }, '(True True True True True True)',
    'my @a=^12; say @a[0,2...10]:exists';
is do { my @a=^12; (@a[0,(2...4)].raku).gist }, '(0, (2, 3, 4))',
    'my @a=^12; say @a[0,(2...4)].raku';
is do { my \r=((1,2),3)[0]; ((r,1).raku).gist }, '((1, 2), 1)',
    'my \\r=((1,2),3)[0]; say (r,1).raku';
is do { my @a=(1,2),3; my \q=@a[0]; ((q,1).raku).gist }, '($(1, 2), 1)',
    'my @a=(1,2),3; my \\q=@a[0]; say (q,1).raku';
is do { my @a=[1,2],3; my \q=@a[0][0]; q=5; (@a.raku).gist }, '[[5, 2], 3]',
    'my @a=[1,2],3; my \\q=@a[0][0]; q=5; say @a.raku';
is do { my @a=1,2,3; my \q=@a[0,1]; q=5; (@a.raku).gist }, '[5, Any, 3]',
    'my @a=1,2,3; my \\q=@a[0,1]; q=5; say @a.raku';
is do { my @a=1,2,3; my \q=@a[0,1]; q[1]=5; (@a.raku).gist }, '[1, 5, 3]',
    'my @a=1,2,3; my \\q=@a[0,1]; q[1]=5; say @a.raku';
is do { my @a=1,2,3; my \q=@a[0,1]; q=(8,9); (@a.raku).gist }, '[8, 9, 3]',
    'my @a=1,2,3; my \\q=@a[0,1]; q=(8,9); say @a.raku';
is do { my @a=1,2,3; my \q=@a[0,1]; (q[0],q[1])=8,9; (@a.raku).gist }, '[8, 9, 3]',
    'my @a=1,2,3; my \\q=@a[0,1]; (q[0],q[1])=8,9; say @a.raku';
is do { (:(+a).raku).gist }, ':(+a)',
    'say :(+a).raku';
is do { (:(+a).params[0].raku).gist }, 'Mu +a',
    'say :(+a).params[0].raku';
is do { (:(+a, *@b, **@c, *%d).raku).gist }, ':(+a, *@b, **@c, *%d)',
    'say :(+a, *@b, **@c, *%d).raku';
is do { (:(Any:_ $c).raku).gist }, ':(Any $c)',
    'say :(Any:_ $c).raku';
is do { (:(Any:_ $c).params[0].modifier.raku).gist }, '""',
    'say :(Any:_ $c).params[0].modifier.raku';
is do { (:(Int:_ $c).raku).gist }, ':(Int $c)',
    'say :(Int:_ $c).raku';
is do { (:(Int:D $c).raku).gist }, ':(Int:D $c)',
    'say :(Int:D $c).raku';
is do { (:(::T $a).raku).gist }, ':(::T  $a)',
    'say :(::T $a).raku';
is do { (:(::T $a, T $b).raku).gist }, ':(::T  $a, T $b)',
    'say :(::T $a, T $b).raku';
is do { (:(Int ::T $a).raku).gist }, ':(::T Int $a)',
    'say :(Int ::T $a).raku';
is do { (:(&f:(Int --> Str)).raku).gist }, ':(&f:(Int $ --> Str))',
    'say :(&f:(Int --> Str)).raku';
is do { (:(&f:(Int $x --> Str)).raku).gist }, ':(&f:(Int $x --> Str))',
    'say :(&f:(Int $x --> Str)).raku';
is do { (:($a = 1+1).raku).gist }, ':($a = 2)',
    'say :($a = 1+1).raku';
is do { (:($a = 2).raku).gist }, ':($a = 2)',
    'say :($a = 2).raku';
is do { (:($a = "x").raku).gist }, ':($a = "x")',
    'say :($a = "x").raku';
is do { (:($a = 1, $b = $a+1).raku).gist }, ':($a = 1, $b = Code.new)',
    'say :($a = 1, $b = $a+1).raku';
is do { (:(1).params[0].usage-name.raku).gist }, '""',
    'say :(1).params[0].usage-name.raku';
is do { (:(1).raku).gist }, ':(1)',
    'say :(1).raku';
is do { (:("a", 2.5).raku).gist }, ':("a", 2.5)',
    'say :("a", 2.5).raku';
is do { (:(1).params[0].name.raku).gist }, '""',
    'say :(1).params[0].name.raku';
is do { (:($a).params[0].usage-name.raku).gist }, '"a"',
    'say :($a).params[0].usage-name.raku';
is do { (:($).params[0].usage-name.raku).gist }, '""',
    'say :($).params[0].usage-name.raku';
is do { (:(&f:(Int --> Str)).ACCEPTS(\(1))).gist }, 'False',
    'say :(&f:(Int --> Str)).ACCEPTS(\\(1))';
is do { (\(1) ~~ :(&f:(Int --> Str))).gist }, 'False',
    'say \\(1) ~~ :(&f:(Int --> Str))';
is do { (\(sub (Int --> Str) {}) ~~ :(&f:(Int --> Str))).gist }, 'True',
    'say \\(sub (Int --> Str) {}) ~~ :(&f:(Int --> Str))';
is do { (:(+@a).raku).gist }, ':(+@a)',
    'say :(+@a).raku';
is do { (:(\a).raku).gist }, ':(\\a)',
    'say :(\\a).raku';
is do { (:(|c).raku).gist }, ':(|c)',
    'say :(|c).raku';
is do { (:(|).raku).gist }, ':(|)',
    'say :(|).raku';
is do { ((sub (Any:_ $a) {}).signature.gist).gist }, '($a)',
    'say (sub (Any:_ $a) {}).signature.gist';
is do { (:(+a).gist).gist }, '(+a)',
    'say :(+a).gist';
is do { (:(::T $a).gist).gist }, '(::T  $a)',
    'say :(::T $a).gist';
is do { my class R1 does Real { method Bridge { 1e0 } }; (R1 .. 3).raku }, 'R1..3',
    'my class R1 does Real { method Bridge { 1e0 } }; R1 .. 3';
is do { my class R1 does Real { method Bridge { 1e0 } }; (1 .. R1).raku }, '1..R1',
    'my class R1 does Real { method Bridge { 1e0 } }; 1 .. R1';
is do { my class R1 does Real { method Bridge { 1e0 } }; (R1 .. R1).raku }, 'R1..R1',
    'my class R1 does Real { method Bridge { 1e0 } }; R1 .. R1';
is do { my class R1 does Real { method Bridge { 1e0 } }; my subset S of R1; (S ..^ 3).raku }, 'S..^3',
    'my class R1 does Real { method Bridge { 1e0 } }; my subset S of R1; S ..^ 3';
is do { my class R1 is Int { method Bridge { 1e0 } }; (R1 .. 3).raku }, 'R1..3',
    'my class R1 is Int { method Bridge { 1e0 } }; R1 .. 3';

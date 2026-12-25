use Test;

# A variable tied to a class with `STORE` hands it the assigned value itself: a
# Seq unread, an Array or a Hash as that container (#24013).
class T does Associative { has $.g; method STORE(\v) { $!g = v.^name ~ " " ~ v.list.raku; self } }
class L does Positional  { has $.g; method STORE(\v) { $!g = v.^name ~ " " ~ v.list.raku; self } }
class N does Positional  { has $.g; method STORE(\v) { $!g = v.^name; self } }
class LS does Positional  { has $.g; method STORE(*@v) { $!g = @v.elems ~ " " ~ @v.raku; self } }
class LI does Positional  { has $.g; method STORE(\v, :$INITIALIZE) { $!g = v.^name ~ " " ~ v.raku ~ " $INITIALIZE"; self } }
class TI does Associative  { has $.g; method STORE(\v, :$INITIALIZE) { $!g = v.^name ~ " " ~ v.list.raku ~ " $INITIALIZE"; self } }
plan 68;

is (do { my @GOT; my @i = 1, 2; my %h is T; %h = @i.map({ a => $_ }); @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (:a(1), :a(2))"｣;
is (do { my @GOT; my %h is T; %h = (a => 1, b => 2).Seq; @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (:a(1), :b(2))"｣;
is (do { my @GOT; my @i = 1, 2; my @l is L; @l = @i.map({ $_ + 1 }); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; my @l is L; @l = (1, 2); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2)"｣;
is (do { my @GOT; my @l is L; @l = 1, 2; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2)"｣;
is (do { my @GOT; my @l is L; @l = 5; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Int (5,)"｣;
is (do { my @GOT; my @l is L; my @b = 1, 2; @l = @b; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2]"｣;
is (do { my @GOT; my @l is L; my %b = a => 2; @l = %b; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Hash (:a(2),)"｣;
is (do { my @GOT; my @l is L; @l = [1, 2]; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2]"｣;
is (do { my @GOT; my @l is L; my $x = [1, 2]; @l = $x; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2]"｣;
is (do { my @GOT; my @l is L; my @i = 1, 2, 3; @l = @i.grep(* > 1); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; my @l is L; @l = 1..3; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Range (1, 2, 3)"｣;
is (do { my @GOT; my @l is L; @l = gather { take 1; take 2 }; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (1, 2)"｣;
is (do { my @GOT; my @l is L; @l = (1, 2, 3).Seq.cache; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2, 3)"｣;
is (do { my @GOT; my @l is N; @l = 1..Inf; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Range"｣;
is (do { my @GOT; my @l is N; @l = (1..Inf).map(* + 1); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq"｣;
is (do { my @GOT; my @l is L; my @i = 1, 2; my &c = { @l = @i.map({ $_ + 1 }) }; c(); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; my @i = 1, 2; my @l is L = @i.map({ $_ + 1 }); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; my %h is T; my %b = a => 1; %h = %b; @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"Hash (:a(1),)"｣;
is (do { my @GOT; my %h is T; %h = a => 1, b => 2; @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"List (:a(1), :b(2))"｣;
is (do { my @GOT; my %h is T; %h = a => 1; @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"Pair (:a(1),)"｣;
is (do { my @GOT; my %h is T; %h = ("a", 1).map({ $_ }); @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (\"a\", 1)"｣;
is (do { my @GOT; my @l is L; my \s = (1, 2).map({ $_ }); @l = s; @GOT.push: (@l.g).gist; try s.list; @GOT.push: ($!.^name).gist; @GOT.join("|") }).raku,
    Q｢"Seq (1, 2)|X::Seq::Consumed"｣;
is (do { my @GOT; my @l is L; @l = (); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List ()"｣;
is (do { my @GOT; my @l is L; @l = Nil; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Nil (Nil,)"｣;
is (do { my @GOT; my @l is L; my $n = 0; @l = (1, 2).map({ $n++; $_ }); @GOT.push: ($n).gist; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"2|Seq (1, 2)"｣;
is (do { my @GOT; class W { has @.a is L; method s { my @i = 1, 2; @!a = @i.map(* + 1); @!a.g } }; @GOT.push: (W.new.s).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; my @l is L; @l = <a b>; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (\"a\", \"b\")"｣;
is (do { my @GOT; my @l is L; @l = "abc".comb; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (\"a\", \"b\", \"c\")"｣;
is (do { my @GOT; my @l is L; @l = |(1, 2), 3; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2, 3)"｣;
is (do { my @GOT; my @l is L; @l = do for 1, 2 { $_ * 2 }; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (2, 4)"｣;
is (do { my @GOT; my @l is L; my @i = 3, 1; @l = @i.sort; @GOT.push: (@l.g).gist; @l = @i.reverse; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (1, 3)|Seq (1, 3)"｣;
is (do { my @GOT; class A34 is Array { }; my @l is A34; my @i = 1, 2; @l = @i.map(* + 1); @GOT.push: (@l.raku).gist; @GOT.join("|") }).raku,
    Q｢"[2, 3]"｣;
is (do { my @GOT; my @l is LS; my @b = 1, 2; @l = @b; @GOT.push: (@l.g).gist; my $x = [1,2]; @l = $x; @GOT.push: (@l.g).gist; @l = (1,2).map(*+1); @GOT.push: (@l.g).gist; @l = 1, (2, 3); @GOT.push: (@l.g).gist; @l = $(1, 2); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"2 [1, 2]|1 [[1, 2],]|2 [2, 3]|3 [1, 2, 3]|1 [(1, 2),]"｣;
is (do { my @GOT; my @l is LS; my %h = a => 1; @l = %h; @GOT.push: (@l.g).gist; @l = a => 1; @GOT.push: (@l.g).gist; @l = (a => 1, b => 2); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"1 [:a(1)]|1 [:a(1)]|2 [:a(1), :b(2)]"｣;
is (do { my @GOT; my @l is LI = 1, 2; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2) True"｣;
is (do { my @GOT; my @b = 1, 2; my @l is LI = @b; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2] True"｣;
is (do { my @GOT; my @l is LI = (1, 2).map(* + 1); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3).Seq True"｣;
is (do { my @GOT; my @l is LI = [1, 2]; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2] True"｣;
is (do { my @GOT; my %b = a => 1; my %l is TI = %b; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"Hash (:a(1),) True"｣;
is (do { my @GOT; my %l is TI = a => 1, b => 2; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"List (:a(1), :b(2)) True"｣;
is (do { my @GOT; my %l is TI = (a => 1, b => 2).Seq; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (:a(1), :b(2)) True"｣;
is (do { my @GOT; my %l is TI = a => 1; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"Pair (:a(1),) True"｣;
is (do { my @GOT; my @l is LI = 5; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Int 5 True"｣;
is (do { my @GOT; my @l is LI = 1..3; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Range 1..3 True"｣;
is (do { my @GOT; my %l is TI = (a => 1).hash; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"Hash (:a(1),) True"｣;
is (do { my @GOT; my @l is L; my @b = 1, 2; @l = @b; @b.push(3); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Array [1, 2]"｣;
is (do { my @GOT; class K does Positional { has $.v; method STORE(\v) { $!v := v; self } }; my @l is K; my @b = 1, 2; @l = @b; @b.push(3); @GOT.push: (@l.v).gist; @GOT.join("|") }).raku,
    Q｢"[1 2 3]"｣;
is (do { my @GOT; class A55 is Array { }; my @l is A55; @l = 1..3; @GOT.push: (@l.raku).gist; @l = "a"; @GOT.push: (@l.raku).gist; my %h = a => 1; @l = %h; @GOT.push: (@l.raku).gist; my @b = 1, 2; @l = @b; @GOT.push: (@l.raku).gist; @l = $@b; @GOT.push: (@l.raku).gist; @GOT.join("|") }).raku,
    Q｢"[1, 2, 3]|[\"a\"]|[:a(1)]|[1, 2]|[[1, 2],]"｣;
is (do { my @GOT; class H56 is Hash { }; my %l is H56; %l = (1, 2).map({ $_ => 1 }); @GOT.push: (%l.sort.raku).gist; %l = a => 1; @GOT.push: (%l.raku).gist; my %h = b => 1; %l = %h; @GOT.push: (%l.raku).gist; @GOT.join("|") }).raku,
    Q｢"(\"1\" => 1, \"2\" => 1).Seq|\{:a(1)}|\{:b(1)}"｣;
is (do { my @GOT; my @l is LI = Nil; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Nil Nil True"｣;
is (do { my @GOT; my @l is LI = (); @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"List () True"｣;
is (do { my @GOT; my @l is LI = Empty; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Slip Empty True"｣;
is (do { my @GOT; my %l is TI = {}; @GOT.push: (%l.g).gist; @GOT.join("|") }).raku,
    Q｢"Hash () True"｣;
is (do { my @GOT; class C65 { has @.a is L; submethod BUILD { @!a = (1, 2).map(* + 1) } }; @GOT.push: (C65.new.a.g).gist; @GOT.join("|") }).raku,
    Q｢"Seq (2, 3)"｣;
is (do { my @GOT; class B66 is BagHash { }; my %b is B66 = <a a b>; @GOT.push: (%b<a>).gist; %b = <c c>.map({ $_ }); @GOT.push: (%b<c>).gist; @GOT.join("|") }).raku,
    Q｢"2|2"｣;
is (do { my @GOT; my %b is BagHash = <a a b>; %b = <c c>.map({ $_ }); @GOT.push: (%b<c>).gist; @GOT.join("|") }).raku,
    Q｢"2"｣;
is (do { my @GOT; my @l is LI = ($ = 5); @GOT.push: (@l.g).gist; my $x = 6; @l = $x; $x = 7; @GOT.push: (@l.g).gist; @GOT.join("|") }).raku,
    Q｢"Int 5 True|Int 6 "｣;
is (do { my @GOT; my %h is TI = 1, 2, 3; @GOT.push: (%h.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2, 3) True"｣;
is (do { my @GOT; class S71 is SetHash { }; my %b is S71 = <a a b>; @GOT.push: (%b.keys.sort).gist; @GOT.join("|") }).raku,
    Q｢"(a b)"｣;
is (do { my @GOT; class B72 is BagHash { }; my %b is B72; %b = <a a b>; @GOT.push: (%b<a>).gist; %b = <c d d>; @GOT.push: (%b<d>).gist; %b = <c c>.map({$_}); @GOT.push: (%b<c>).gist; @GOT.join("|") }).raku,
    Q｢"2|2|2"｣;
is (do { my @GOT; class H73 is Hash { }; try { my %b is H73 = <a a b> }; @GOT.push: ($!.^name).gist; @GOT.join("|") }).raku,
    Q｢"X::Hash::Store::OddNumber"｣;
is (do { my @GOT; class H74 is Hash { }; my %b is H74 = <a 1 b 2>; @GOT.push: (%b.sort).gist; @GOT.join("|") }).raku,
    Q｢"(a => 1 b => 2)"｣;
is (do { my @GOT; my %b is Map = <a 1 b 2>; @GOT.push: (%b.sort).gist; my %c is BagHash = <a a>; @GOT.push: (%c<a>).gist; my %d is Hash = <a 1>; @GOT.push: (%d).gist; @GOT.join("|") }).raku,
    Q｢"(a => 1 b => 2)|2|\{a => 1}"｣;
is (do { my @GOT; role R76 is Hash { }; my %b is R76 = <a 1 b 2>; @GOT.push: (%b.sort).gist; @GOT.join("|") }).raku,
    Q｢"(a => 1 b => 2)"｣;
is (do { my @GOT; my class T77 does Associative { has $.g; method STORE(\v, *%) { $!g = v.raku; self } }; my %b is T77 = 1, 2, 3; @GOT.push: (%b.g).gist; @GOT.push: ((my %c is T77 = 5, 6, 7).g).gist; @GOT.join("|") }).raku,
    Q｢"(1, 2, 3)|(5, 6, 7)"｣;
is (do { my @GOT; our %o78 is TI = 1, 2, 3; @GOT.push: (%o78.g).gist; @GOT.join("|") }).raku,
    Q｢"List (1, 2, 3) True"｣;
is (do { my @GOT; class N79 does Associative { }; try { my %b is N79 = 1, 2, 3 }; @GOT.push: ($!.^name).gist; @GOT.join("|") }).raku,
    Q｢"X::Assignment::RO"｣;

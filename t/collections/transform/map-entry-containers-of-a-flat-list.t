use Test;

plan 77;

# The values of a Map built from a flat list of keys and values (#25961).

is do { my $x = 1; my %m is Map = "k", $x; try { %m<k> = 9 }; join("", ($x, %m,).map(*.gist)) }, '9Map.new((k => 9))',
    'my $x = 1; my %m is Map = "k", $x; try { %m<k> = 9 }';
is do { my $x = 1; my %m is Map = k => $x; try { %m<k> = 9 }; join("", ($x, %m,).map(*.gist)) }, '9Map.new((k => 9))',
    'my $x = 1; my %m is Map = k => $x; try { %m<k> = 9 }';
is do { my $x = 1; my %m is Map = (k => $x, l => 2); try { %m<l> = 9 }; join("", ($!.^name, %m,).map(*.gist)) }, 'X::AdHocMap.new((k => 1, l => 2))',
    'my $x = 1; my %m is Map = (k => $x, l => 2); try { %m<l> = 9 }';
is do { my @p = "a", 1; my %m is Map = @p; %m<a> = 5; (@p).gist }, '[a 5]',
    'my @p = "a", 1; my %m is Map = @p; %m<a> = 5';
is do { my @p = "a", 1; my %m is Map = @p; @p[1] = 7; (%m).gist }, 'Map.new((a => 7))',
    'my @p = "a", 1; my %m is Map = @p; @p[1] = 7';
is do { my %h = a => 1; my %m is Map = %h; %h<a> = 5; (%m).gist }, 'Map.new((a => 5))',
    'my %h = a => 1; my %m is Map = %h; %h<a> = 5';
is do { my %h = a => 1; my %m is Map = %h; try { %m<a> = 5 }; join("", (%h, %m, $!.^name,).map(*.gist)) }, '{a => 5}Map.new((a => 5))Nil',
    'my %h = a => 1; my %m is Map = %h; try { %m<a> = 5 }';
is do { my $x = 1; my %m is Map = "k", $x; $x = 4; (%m).gist }, 'Map.new((k => 4))',
    'my $x = 1; my %m is Map = "k", $x; $x = 4';
is do { my $x = 1; my %m is Map = "k", $x; (%m<k>.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m is Map = "k", $x';
is do { my %m is Map = "k", 1; (%m<k>.VAR.^name).gist }, 'Int',
    'my %m is Map = "k", 1';
is do { my %m is Map = k => 1; (%m<k>.VAR.^name).gist }, 'Int',
    'my %m is Map = k => 1';
is do { my @p = (a => 1), (b => 2); my %m is Map = @p; (%m<a>.VAR.^name).gist }, 'Int',
    'my @p = (a => 1), (b => 2); my %m is Map = @p';
is do { my @p = (a => 1), (b => 2); my %m is Map = @p; try { %m<a> = 3 }; join("", (@p, $!.^name,).map(*.gist)) }, '[a => 1 b => 2]X::AdHoc',
    'my @p = (a => 1), (b => 2); my %m is Map = @p; try { %m<a> = 3 }';
is do { my $z = 0; ((1..4).Map{1}.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; join("", ((1, 2, 3, 4).Map{1}.VAR.^name,).map(*.gist)) }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; (<a 1 b 2>.Map<a>.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; ((1..4).Map.raku).gist }, 'Map.new(("1" => 2,"3" => 4))',
    'my $z = 0';
is do { my @l = 1..4; (@l.Map{1}.VAR.^name).gist }, 'Scalar',
    'my @l = 1..4';
is do { my $z = 0; ((1,2).map({ $_ }).Map{1}.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my class C is Map {}; my $c = C.new("k", 1); ($c<k>.VAR.^name).gist }, 'Int',
    'my class C is Map {}; my $c = C.new("k", 1)';
is do { my class C is Map {}; my $x = 1; my $c = C.new(k => $x); ($c).gist }, 'C.new((k => 1))',
    'my class C is Map {}; my $x = 1; my $c = C.new(k => $x)';
is do { my class C is Map {}; my $x = 1; my $c = C.new((k => $x)); try { $c<k> = 9 }; ($x).gist }, '9',
    'my class C is Map {}; my $x = 1; my $c = C.new((k => $x)); try { $c<k> = 9 }';
is do { my %m is Map = "k", 1; try { %m<k> = 2 }; join("", ($!.^name, %m,).map(*.gist)) }, 'X::AdHocMap.new((k => 1))',
    'my %m is Map = "k", 1; try { %m<k> = 2 }';
is do { my $x = 1; our %m is Map = "k", $x; try { %m<k> = 9 }; ($x).gist }, '9',
    'my $x = 1; our %m is Map = "k", $x; try { %m<k> = 9 }';
is do { my $x = 1; my %m is Map = ("k", $x), ("l", 3); (%m).gist }, 'Map.new((k 1 => (l 3)))',
    'my $x = 1; my %m is Map = ("k", $x), ("l", 3)';
is do { my $x = 1; my %m is Map = Map.new("k", $x); try { %m<k> = 9 }; join("", ($x, %m,).map(*.gist)) }, '1Map.new((k => 9))',
    'my $x = 1; my %m is Map = Map.new("k", $x); try { %m<k> = 9 }';
is do { my @p = "a", 1, "b", 2; my %m is Map = @p; %m<a>++; (@p).gist }, '[a 2 b 2]',
    'my @p = "a", 1, "b", 2; my %m is Map = @p; %m<a>++';
is do { my @p = "a", [1,2]; my %m is Map = @p; (%m.raku).gist }, 'Map.new((:a($[1, 2])))',
    'my @p = "a", [1,2]; my %m is Map = @p';
is do { my $l = (1,2); my %m is Map = "k", $l; (%m.raku).gist }, 'Map.new((:k($(1, 2))))',
    'my $l = (1,2); my %m is Map = "k", $l';
is do { my %m is Map = "k", (1,2); (%m.raku).gist }, 'Map.new((:k((1, 2))))',
    'my %m is Map = "k", (1,2)';
is do { my @p = "a", 1; my %m is Map = "k", @p[1]; try { %m<k> = 4 }; (@p).gist }, '[a 4]',
    'my @p = "a", 1; my %m is Map = "k", @p[1]; try { %m<k> = 4 }';
is do { my $x = 1; my %m is Map = (a => 5), "k", $x; try { %m<k> = 4 }; join("", ($x, %m,).map(*.gist)) }, '4Map.new((a => 5, k => 4))',
    'my $x = 1; my %m is Map = (a => 5), "k", $x; try { %m<k> = 4 }';
is do { my %h = a => 1; my $x = 2; my %m is Map = %h, "k", $x; try { %m<k> = 4; %m<a> = 7 }; join("", ($x, %h,).map(*.gist)) }, '4{a => 7}',
    'my %h = a => 1; my $x = 2; my %m is Map = %h, "k", $x; try { %m<k> = 4; %m<a> = 7 }';
is do { my $x = Nil; my %m is Map = "k", Nil; (%m.raku).gist }, 'Map.new((:k(Nil)))',
    'my $x = Nil; my %m is Map = "k", Nil';
is do { my %m is Map = "k", my $q = 3; try { %m<k> = 4 }; (%m).gist }, 'Map.new((k => 4))',
    'my %m is Map = "k", my $q = 3; try { %m<k> = 4 }';
is do { my Int $x = 1; my %m is Map = "k", $x; try { %m<k> = "s" }; join("", ($!.^name, $x,).map(*.gist)) }, 'X::TypeCheck::Assignment1',
    'my Int $x = 1; my %m is Map = "k", $x; try { %m<k> = "s" }';
is do { my $x = 1; my %m is Map = "k", $x, "k", 2; (%m).gist }, 'Map.new((k => 2))',
    'my $x = 1; my %m is Map = "k", $x, "k", 2';
is do { my $x = 1; my %m is Map = "k", 2, "k", $x; try { %m<k> = 4 }; ($x).gist }, '4',
    'my $x = 1; my %m is Map = "k", 2, "k", $x; try { %m<k> = 4 }';
is do { my @p = (a => 1), (b => 2); my %m is Map = @p; (%m.raku).gist }, 'Map.new((:a(1),:b(2)))',
    'my @p = (a => 1), (b => 2); my %m is Map = @p';
is do { my $p = (a => 1); my %m is Map = $p; (%m.raku).gist }, 'Map.new((:a(1)))',
    'my $p = (a => 1); my %m is Map = $p';
is do { my $x = 1; my %m is Map = ("k", $x); try { %m<k> = 4 }; ($x).gist }, '4',
    'my $x = 1; my %m is Map = ("k", $x); try { %m<k> = 4 }';
is do { my $x = 1; my %m is Map = ("k", $x).List; try { %m<k> = 4 }; ($x).gist }, '4',
    'my $x = 1; my %m is Map = ("k", $x).List; try { %m<k> = 4 }';
is do { my $x = 1; my %m is Map = <a b> Z ($x, 2); try { %m<a> = 4 }; join("", ($x, %m,).map(*.gist)) }, '1Map.new((a 1 => (b 2)))',
    'my $x = 1; my %m is Map = <a b> Z ($x, 2); try { %m<a> = 4 }';
is do { my $x = 1; my %m is Map = ("a", $x), ("b", 2); (%m).gist }, 'Map.new((a 1 => (b 2)))',
    'my $x = 1; my %m is Map = ("a", $x), ("b", 2)';
is do { my $x = 1; my %m is Map = ("a", $x).Seq; try { %m<a> = 4 }; join("", ($x, %m,).map(*.gist)) }, '4Map.new((a => 4))',
    'my $x = 1; my %m is Map = ("a", $x).Seq; try { %m<a> = 4 }';
is do { my $x = 1; my %m is Map = gather { take "a"; take $x }; try { %m<a> = 4 }; join("", ($x, %m,).map(*.gist)) }, '1Map.new((a => 1))',
    'my $x = 1; my %m is Map = gather { take "a"; take $x }; try { %m<a> = 4 }';
is do { my $x = (1,2); (("a",$x).Map.raku).gist }, 'Map.new((:a($(1, 2))))',
    'my $x = (1,2)';
is do { my $x = 1; my $m = ("a",$x).Map; try { $m<a> = 3 }; join("", ($x, $m, $!.^name,).map(*.gist)) }, '1Map.new((a => 3))Nil',
    'my $x = 1; my $m = ("a",$x).Map; try { $m<a> = 3 }';
is do { my $m = (a => 1).Map; ($m<a>.VAR.^name).gist }, 'Int',
    'my $m = (a => 1).Map';
is do { my $m = ("a", Nil).Map; ($m.raku).gist }, '$(Map.new((:a(Any))))',
    'my $m = ("a", Nil).Map';
is do { my $m = ("a", Int).Map; ($m.raku).gist }, '$(Map.new((:a(Int))))',
    'my $m = ("a", Int).Map';
is do { my $m = ("a", 1).Map; my $n = $m.Map; join("", ($n =:= $m, $m eqv Map.new("a", 1),).map(*.gist)) }, 'FalseTrue',
    'my $m = ("a", 1).Map; my $n = $m.Map';
is do { my $z = 0; join("", (("a", 1).Map eqv Map.new((a => 1)),).map(*.gist)) }, 'True',
    'my $z = 0';
is do { my $m = ("a", 1).Map; my %h = $m; %h<a> = 5; ($m).gist }, 'Map.new((a => 1))',
    'my $m = ("a", 1).Map; my %h = $m; %h<a> = 5';
is do { my $m = ("a", 1).Map; my %h = %$m; %h<a> = 5; join("", ($m, $m.values, $m.pairs,).map(*.gist)) }, 'Map.new((a => 1))(1)(a => 1)',
    'my $m = ("a", 1).Map; my %h = %$m; %h<a> = 5';
is do { my $m = ("a", 1).Map; sub f(:$a) { $a }; (f(|$m)).gist }, '1',
    'my $m = ("a", 1).Map; sub f(:$a) { $a }';
is do { my $x = 1; my %m := Map.new("1", $x); (%m{1}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new("1", $x)';
is do { my $x = 1; my %m := Map.new("1", $x); (%m<1>.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new("1", $x)';
is do { my $x = 1; my %m := Map.new("1", $x); (%m{"1"}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new("1", $x)';
is do { my $x = 1; my %m := Map.new("1", $x); my $k = 1; (%m{$k}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new("1", $x); my $k = 1';
is do { my $x = 1; my %m := Map.new("1", $x); my $k = "1"; (%m{$k}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new("1", $x); my $k = "1"';
is do { my $x = 1; my %m := Map.new((1 => $x)); (%m{1}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new((1 => $x))';
is do { my $x = 1; my %m := Map.new((1 => $x)); try { %m{1} = 3 }; ($x).gist }, '3',
    'my $x = 1; my %m := Map.new((1 => $x)); try { %m{1} = 3 }';
is do { my $x = 1; my %m := Map.new((1 => $x)); try { %m<1>++ }; ($x).gist }, '2',
    'my $x = 1; my %m := Map.new((1 => $x)); try { %m<1>++ }';
is do { my $x = 1; my %m := Map.new((1 => $x)); my $r := %m{1}; try { $r = 3 }; ($x).gist }, '3',
    'my $x = 1; my %m := Map.new((1 => $x)); my $r := %m{1}; try { $r = 3 }';
is do { my $x = 1; my %m := Map.new((1 => $x)); my $r := %m<1>; try { $r = 3 }; ($x).gist }, '3',
    'my $x = 1; my %m := Map.new((1 => $x)); my $r := %m<1>; try { $r = 3 }';
is do { my $x = 1; my %m := Map.new((1 => $x)); $_ = 4 for %m{1}; ($x).gist }, '4',
    'my $x = 1; my %m := Map.new((1 => $x)); $_ = 4 for %m{1}';
is do { my $x = 1; my %m := Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f(%m{1}); ($x).gist }, '5',
    'my $x = 1; my %m := Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f(%m{1})';
is do { my $x = 1; my %m := Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f(%m<1>); ($x).gist }, '5',
    'my $x = 1; my %m := Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f(%m<1>)';
is do { my $x = 1; my $m = Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f($m{1}); ($x).gist }, '5',
    'my $x = 1; my $m = Map.new((1 => $x)); sub f($p is rw) { $p = 5 }; f($m{1})';
is do { my $x = 1; my %m := Map.new((1.5 => $x)); (%m{1.5}.VAR.^name).gist }, 'Scalar',
    'my $x = 1; my %m := Map.new((1.5 => $x))';
is do { my $z = 0; ((1,2,3,4).Map{1}.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; (<a 1 b 2>.Map{"a"}.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; (("a",1).Map<a>.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $z = 0; ((1,2).Map<1>.VAR.^name).gist }, 'Scalar',
    'my $z = 0';
is do { my $m = (1,2).Map; ($m<1>.VAR.^name).gist }, 'Scalar',
    'my $m = (1,2).Map';
is do { my $m = (1..4).Map; ($m<1>.VAR.^name).gist }, 'Scalar',
    'my $m = (1..4).Map';

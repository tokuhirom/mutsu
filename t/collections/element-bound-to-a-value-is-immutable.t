use Test;

# An element or a raw parameter bound to an item without a container refuses an assignment.

plan 97;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @z; @z[0] := 5; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[5]', 'my @z; @z[0] := 5; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my %z; %z<a> := 5; try %z<a> = 2; out $!.defined; out %z;
    is @out.join('~'), 'True~{a => 5}', 'my %z; %z<a> := 5; try %z<a> = 2; say $!.defined; say %z';
}

{
    @out = ();
    my %h is Map = a => 1; my $z := %h<a>; try $z = 2; out $!.defined; out $z;
    is @out.join('~'), 'True~1', 'my %h is Map = a => 1; my $z := %h<a>; try $z = 2; say $!.defined; say $z';
}

{
    @out = ();
    my $m = Map.new((a => 1)); my %z; %z<a> := $m<a>; try %z<a> = 2; out $!.defined; out %z;
    is @out.join('~'), 'True~{a => 1}', 'my $m = Map.new((a => 1)); my %z; %z<a> := $m<a>; try %z<a> = 2; say $!.defined; say %z';
}

{
    @out = ();
    my $m = Map.new((a => 1)); my $z := $m<a>; try $z = 2; out $!.defined; out $z;
    is @out.join('~'), 'True~1', 'my $m = Map.new((a => 1)); my $z := $m<a>; try $z = 2; say $!.defined; say $z';
}

{
    @out = ();
    my $l = (1,2); my @z; @z[0] := $l[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $l = (1,2); my @z; @z[0] := $l[0]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $x = 1; my %h is Map = a => $x; my @z; @z[0] := %h<a>; @z[0] = 2; out $x;
    is @out.join('~'), '2', 'my $x = 1; my %h is Map = a => $x; my @z; @z[0] := %h<a>; @z[0] = 2; say $x';
}

{
    @out = ();
    my %h is Map = a => 1; my @z; @z[0] := %h<zz>; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[Nil]', 'my %h is Map = a => 1; my @z; @z[0] := %h<zz>; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    for ((1, 2),) -> ($a is raw, $b is raw) { try $b = 3; out $!.defined, $b };
    is @out.join('~'), 'True2', 'for ((1, 2),) -> ($a is raw, $b is raw) { try $b = 3; say $!.defined, $b }';
}

{
    @out = ();
    for ((1, 2),) -> (\a, $b) { try a = 3; out $!.defined, a };
    is @out.join('~'), 'True1', 'for ((1, 2),) -> (\\a, $b) { try a = 3; say $!.defined, a }';
}

{
    @out = ();
    my $x = 1; for (($x, 2),) -> ($a is raw, $b) { $a = 3 }; out $x;
    is @out.join('~'), '3', 'my $x = 1; for (($x, 2),) -> ($a is raw, $b) { $a = 3 }; say $x';
}

{
    @out = ();
    sub f(($a is raw, $b)) { try $a = 3; out $!.defined, $a }; f((1,2));
    is @out.join('~'), 'True1', 'sub f(($a is raw, $b)) { try $a = 3; say $!.defined, $a }; f((1,2))';
}

{
    @out = ();
    my @a = 1,2; for (@a,) -> ($a is raw, $b) { $a = 3 }; out @a;
    is @out.join('~'), '[3 2]', 'my @a = 1,2; for (@a,) -> ($a is raw, $b) { $a = 3 }; say @a';
}

{
    @out = ();
    my $x = 2; for ((1,$x),) -> [$p, *@r] { try @r[0] = 9; out $!.defined, $x };
    is @out.join('~'), 'False2', 'my $x = 2; for ((1,$x),) -> [$p, *@r] { try @r[0] = 9; say $!.defined, $x }';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r[0] = 9; out $!.defined, @r.raku }; f((1,2));
    is @out.join('~'), 'True[2]', 'sub f([$p, *@r]) { try @r[0] = 9; say $!.defined, @r.raku }; f((1,2))';
}

{
    @out = ();
    sub f($p, *@r) { try @r[0] = 9; out $!.defined, @r.raku }; f(1,2);
    is @out.join('~'), 'True[2]', 'sub f($p, *@r) { try @r[0] = 9; say $!.defined, @r.raku }; f(1,2)';
}

{
    @out = ();
    sub f([$p, *@r]) { @r.push(4); out @r.raku }; f((1,2));
    is @out.join('~'), '[2, 4]', 'sub f([$p, *@r]) { @r.push(4); say @r.raku }; f((1,2))';
}

{
    @out = ();
    my %h = a => 1; for %h.kv { try $_ = 9 }; out %h;
    is @out.join('~'), '{a => 9}', 'my %h = a => 1; for %h.kv { try $_ = 9 }; say %h';
}

{
    @out = ();
    my %h = a => 1; %h.kv.map(-> $k, $v is rw { $v = 9 }).eager; out %h;
    is @out.join('~'), '{a => 9}', 'my %h = a => 1; %h.kv.map(-> $k, $v is rw { $v = 9 }).eager; say %h';
}

{
    @out = ();
    my @a = 1,2; @a.kv.map(-> $k, $v is rw { $v = 9 }).eager; out @a;
    is @out.join('~'), '[9 9]', 'my @a = 1,2; @a.kv.map(-> $k, $v is rw { $v = 9 }).eager; say @a';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ $_ = 9 if $_ eq 1 }).eager; out $!.defined, %h;
    is @out.join('~'), 'False{a => 9}', 'my %h = a => 1; try %h.kv.map({ $_ = 9 if $_ eq 1 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my @a = 1,2; for @a.kv { try $_ = 9 }; out @a;
    is @out.join('~'), '[9 9]', 'my @a = 1,2; for @a.kv { try $_ = 9 }; say @a';
}

{
    @out = ();
    my %h = a => 1; try %h.kv.map({ .=uc }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.kv.map({ .=uc }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.pairs.map({ $_ = 9 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.pairs.map({ $_ = 9 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my %h = a => 1; try %h.keys.map({ $_ = 9 }).eager; out $!.defined, %h;
    is @out.join('~'), 'True{a => 1}', 'my %h = a => 1; try %h.keys.map({ $_ = 9 }).eager; say $!.defined, %h';
}

{
    @out = ();
    my @a = 1,2; try @a.keys.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.keys.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.pairs.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.pairs.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try @a.antipairs.map({ $_ = 9 }).eager; out $!.defined, @a;
    is @out.join('~'), 'True[1 2]', 'my @a = 1,2; try @a.antipairs.map({ $_ = 9 }).eager; say $!.defined, @a';
}

{
    @out = ();
    my @a = 1,2; try (@a Z @a).map({ $_ = 9 }).eager; out $!.^name;
    is @out.join('~'), 'X::AdHoc', 'my @a = 1,2; try (@a Z @a).map({ $_ = 9 }).eager; say $!.^name';
}

{
    @out = ();
    my @a = 1,2; try (@a X @a).map({ $_ = 9 }).eager; out $!.^name;
    is @out.join('~'), 'X::AdHoc', 'my @a = 1,2; try (@a X @a).map({ $_ = 9 }).eager; say $!.^name';
}

{
    @out = ();
    my @a = 1,2; try (1,2).map({ $_ = 9 }).eager; out $!.^name;
    is @out.join('~'), 'X::AdHoc', 'my @a = 1,2; try (1,2).map({ $_ = 9 }).eager; say $!.^name';
}

{
    @out = ();
    my @a = 1,2; try for (@a Z @a) { $_ = 9 }; out $!.^name;
    is @out.join('~'), 'X::AdHoc', 'my @a = 1,2; try for (@a Z @a) { $_ = 9 }; say $!.^name';
}

{
    @out = ();
    my int @a = 1,2; my @z; @z[0] := @a[0]; try @z[0] = 2; out $!.defined; out @z, @a;
    is @out.join('~'), 'False~[2][2 2]', 'my int @a = 1,2; my @z; @z[0] := @a[0]; try @z[0] = 2; say $!.defined; say @z, @a';
}

{
    @out = ();
    my @a[2] = 1,2; my @z; @z[0] := @a[0]; @z[0] = 2; out @z, @a;
    is @out.join('~'), '[2][2 2]', 'my @a[2] = 1,2; my @z; @z[0] := @a[0]; @z[0] = 2; say @z, @a';
}

{
    @out = ();
    my $b = Buf.new(1,2); my @z; try { @z[0] := $b[0]; @z[0] = 2 }; out $!.defined; out $b;
    is @out.join('~'), 'False~Buf:0x<02 02>', 'my $b = Buf.new(1,2); my @z; try { @z[0] := $b[0]; @z[0] = 2 }; say $!.defined; say $b';
}

{
    @out = ();
    my $s = (1,2).Seq; my @z; @z[0] := $s[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $s = (1,2).Seq; my @z; @z[0] := $s[0]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $r = 1..3; my @z; @z[0] := $r[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $r = 1..3; my @z; @z[0] := $r[0]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $c = \(1,2); my @z; @z[0] := $c[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $c = \\(1,2); my @z; @z[0] := $c[0]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    "ab" ~~ /(.)(.)/; my @z; @z[0] := $/[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[｢a｣]', '"ab" ~~ /(.)(.)/; my @z; @z[0] := $/[0]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $x = 1; my $l = ($x,2); my @z; @z[0] := $l[0]; @z[0] = 2; out @z, $x;
    is @out.join('~'), '[2]2', 'my $x = 1; my $l = ($x,2); my @z; @z[0] := $l[0]; @z[0] = 2; say @z, $x';
}

{
    @out = ();
    my $x = 1; my $l = ($x,2); my @z; @z[0] := $l[1]; try @z[0] = 3; out @z, $x, $!.defined;
    is @out.join('~'), '[2]1True', 'my $x = 1; my $l = ($x,2); my @z; @z[0] := $l[1]; try @z[0] = 3; say @z, $x, $!.defined';
}

{
    @out = ();
    my @l := (1,2); my @z; @z[0] := @l[0]; try @z[0] = 3; out @z, $!.defined;
    is @out.join('~'), '[1]True', 'my @l := (1,2); my @z; @z[0] := @l[0]; try @z[0] = 3; say @z, $!.defined';
}

{
    @out = ();
    my @l := (1,[3]); my @z; @z[0] := @l[1]; @z[0][0] = 4; out @z, @l;
    is @out.join('~'), '[[4]](1 [4])', 'my @l := (1,[3]); my @z; @z[0] := @l[1]; @z[0][0] = 4; say @z, @l';
}

{
    @out = ();
    my %h; my $h = Map.new((a=>1)); %h<q> := $h<a>; try %h<q>++; out %h, $!.defined;
    is @out.join('~'), '{q => 1}True', 'my %h; my $h = Map.new((a=>1)); %h<q> := $h<a>; try %h<q>++; say %h, $!.defined';
}

{
    @out = ();
    my %h; my $h = Map.new((a=>1)); %h<q> := $h<a>; %h<q>:delete; %h<q> = 4; out %h;
    is @out.join('~'), '{q => 4}', 'my %h; my $h = Map.new((a=>1)); %h<q> := $h<a>; %h<q>:delete; %h<q> = 4; say %h';
}

{
    @out = ();
    my %h; my $h = Map.new((a=>1)); %h<q> := $h<b>; try %h<q> = 4; out %h, $!.defined;
    is @out.join('~'), '{q => Nil}True', 'my %h; my $h = Map.new((a=>1)); %h<q> := $h<b>; try %h<q> = 4; say %h, $!.defined';
}

{
    @out = ();
    my @a = 1,2; my @z; @z[0] := @a[5]; @z[0] = 2; out @z, @a;
    is @out.join('~'), '[2][1 2 (Any) (Any) (Any) 2]', 'my @a = 1,2; my @z; @z[0] := @a[5]; @z[0] = 2; say @z, @a';
}

{
    @out = ();
    my %a; my @z; @z[0] := %a<x>; @z[0] = 2; out @z, %a;
    is @out.join('~'), '[2]{x => 2}', 'my %a; my @z; @z[0] := %a<x>; @z[0] = 2; say @z, %a';
}

{
    @out = ();
    my %a; my @z; @z[0] := %a<x><y>; @z[0] = 2; out @z, %a;
    is @out.join('~'), '[2]{x => {y => 2}}', 'my %a; my @z; @z[0] := %a<x><y>; @z[0] = 2; say @z, %a';
}

{
    @out = ();
    my $b = set(1,2); my @z; @z[0] := $b{1}; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[True]', 'my $b = set(1,2); my @z; @z[0] := $b{1}; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $b = bag(1,2); my @z; @z[0] := $b{1}; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $b = bag(1,2); my @z; @z[0] := $b{1}; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my %b is BagHash = 1=>1; my @z; @z[0] := %b<1>; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'False~[2]', 'my %b is BagHash = 1=>1; my @z; @z[0] := %b<1>; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $l = (1,2); my @z; @z[0] := $l[0]; @z[0] := 7; out @z;
    is @out.join('~'), '[7]', 'my $l = (1,2); my @z; @z[0] := $l[0]; @z[0] := 7; say @z';
}

{
    @out = ();
    my $l = (1,2); my @z; @z[0] := $l[0]; my @y = @z; @y[0] = 5; out @y, @z;
    is @out.join('~'), '[5][1]', 'my $l = (1,2); my @z; @z[0] := $l[0]; my @y = @z; @y[0] = 5; say @y, @z';
}

{
    @out = ();
    my $l = ((1,2),3); my @z; @z[0] := $l[0][1]; try @z[0] = 9; out $!.defined; out @z;
    is @out.join('~'), 'True~[2]', 'my $l = ((1,2),3); my @z; @z[0] := $l[0][1]; try @z[0] = 9; say $!.defined; say @z';
}

{
    @out = ();
    my class A { has $.a = (1,2) }; my $o = A.new; my @z; @z[0] := $o.a[0]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my class A { has $.a = (1,2) }; my $o = A.new; my @z; @z[0] := $o.a[0]; try @z[0] = 2; say $!.define';
}

{
    @out = ();
    my $i = 0; my $l = (1,2); my @z; @z[0] := $l[$i]; try @z[0] = 2; out $!.defined; out @z;
    is @out.join('~'), 'True~[1]', 'my $i = 0; my $l = (1,2); my @z; @z[0] := $l[$i]; try @z[0] = 2; say $!.defined; say @z';
}

{
    @out = ();
    my $i = 1; my @l = 1,2; my @z; @z[0] := @l[*-1]; @z[0] = 5; out @l, @z;
    is @out.join('~'), '[1 5][5]', 'my $i = 1; my @l = 1,2; my @z; @z[0] := @l[*-1]; @z[0] = 5; say @l, @z';
}

{
    @out = ();
    for ((1,2),) -> ($a is raw, $b) { try $a = 3; out $!.defined, $a };
    is @out.join('~'), 'True1', 'for ((1,2),) -> ($a is raw, $b) { try $a = 3; say $!.defined, $a }';
}

{
    @out = ();
    for ((1,2),) -> ($a is raw, $b is raw) { try $b = 3; out $!.defined, $b };
    is @out.join('~'), 'True2', 'for ((1,2),) -> ($a is raw, $b is raw) { try $b = 3; say $!.defined, $b }';
}

{
    @out = ();
    for ((1,2),) -> ($a is raw, $b) { try $a++; out $!.defined, $a };
    is @out.join('~'), 'True1', 'for ((1,2),) -> ($a is raw, $b) { try $a++; say $!.defined, $a }';
}

{
    @out = ();
    for ([1,2],) -> ($a is raw, $b) { try $a = 3; out $!.defined, $a };
    is @out.join('~'), 'False3', 'for ([1,2],) -> ($a is raw, $b) { try $a = 3; say $!.defined, $a }';
}

{
    @out = ();
    my @a = [1,2],[3,4]; for @a -> ($a is raw, $b) { $a = 9 }; out @a;
    is @out.join('~'), '[[9 2] [9 4]]', 'my @a = [1,2],[3,4]; for @a -> ($a is raw, $b) { $a = 9 }; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; for @a -> ($a is rw, $b) { $a = 9 }; out @a;
    is @out.join('~'), '[[9 2] [9 4]]', 'my @a = [1,2],[3,4]; for @a -> ($a is rw, $b) { $a = 9 }; say @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; for @a -> [$a is rw, $b] { $a = 9 }; out @a;
    is @out.join('~'), '[[9 2] [9 4]]', 'my @a = [1,2],[3,4]; for @a -> [$a is rw, $b] { $a = 9 }; say @a';
}

{
    @out = ();
    my ($x,$y) = 1,2; for (($x,$y),) -> ($a is raw, $b) { $a = 9 }; out $x;
    is @out.join('~'), '9', 'my ($x,$y) = 1,2; for (($x,$y),) -> ($a is raw, $b) { $a = 9 }; say $x';
}

{
    @out = ();
    for (([1],2),) -> (@a is raw, $b) { @a[0] = 3; out @a };
    is @out.join('~'), '[3]', 'for (([1],2),) -> (@a is raw, $b) { @a[0] = 3; say @a }';
}

{
    @out = ();
    for (([1],2),) -> ($a is raw, $b) { try $a = 3; out $!.defined, $a };
    is @out.join('~'), 'True[1]', 'for (([1],2),) -> ($a is raw, $b) { try $a = 3; say $!.defined, $a }';
}

{
    @out = ();
    for (([1],2),) -> ($a is raw, $b) { $a[0] = 3; out $a };
    is @out.join('~'), '[3]', 'for (([1],2),) -> ($a is raw, $b) { $a[0] = 3; say $a }';
}

{
    @out = ();
    for ({a=>1},) -> (:$a is raw) { try $a = 3; out $!.defined, $a };
    is @out.join('~'), 'False3', 'for ({a=>1},) -> (:$a is raw) { try $a = 3; say $!.defined, $a }';
}

{
    @out = ();
    for (\(1, :a(2)),) -> ($b is raw, :$a is raw) { try $a = 3; out $!.defined, $a; try $b = 3; out $!.defined };
    is @out.join('~'), 'True2~True', 'for (\\(1, :a(2)),) -> ($b is raw, :$a is raw) { try $a = 3; say $!.defined, $a; try $b = 3; say $!.d';
}

{
    @out = ();
    my %h = a=>1; for %h -> (:$key is raw, :$value is raw) { try $value = 3; out $!.defined; try $key = 3; out $!.defined }; out %h;
    is @out.join('~'), 'False~True~{a => 3}', 'my %h = a=>1; for %h -> (:$key is raw, :$value is raw) { try $value = 3; say $!.defined; try $key = ';
}

{
    @out = ();
    for ((1,2),) -> ($p, *@r) { try @r.push(9); out $!.defined, @r };
    is @out.join('~'), 'False[2 9]', 'for ((1,2),) -> ($p, *@r) { try @r.push(9); say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, *@r) { try @r[3] = 9; out $!.defined, @r };
    is @out.join('~'), 'False[2 (Any) (Any) 9]', 'for ((1,2),) -> ($p, *@r) { try @r[3] = 9; say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, *@r is copy) { try @r[0] = 9; out $!.defined, @r };
    is @out.join('~'), 'False[9]', 'for ((1,2),) -> ($p, *@r is copy) { try @r[0] = 9; say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, *@r is raw) { try @r[0] = 9; out $!.defined, @r };
    is @out.join('~'), 'True(2)', 'for ((1,2),) -> ($p, *@r is raw) { try @r[0] = 9; say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, **@r) { try @r[0] = 9; out $!.defined, @r };
    is @out.join('~'), 'False[9]', 'for ((1,2),) -> ($p, **@r) { try @r[0] = 9; say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, +@r) { try @r[0] = 9; out $!.defined, @r };
    is @out.join('~'), 'False[9]', 'for ((1,2),) -> ($p, +@r) { try @r[0] = 9; say $!.defined, @r }';
}

{
    @out = ();
    for ((1,2),) -> ($p, +r) { try r[0] = 9; out $!.defined, r };
    is @out.join('~'), 'True(2)', 'for ((1,2),) -> ($p, +r) { try r[0] = 9; say $!.defined, r }';
}

{
    @out = ();
    my @a = 1,2; for (@a,) -> ($p, *@r) { try @r[0] = 9; out $!.defined, @r }; out @a;
    is @out.join('~'), 'False[9]~[1 2]', 'my @a = 1,2; for (@a,) -> ($p, *@r) { try @r[0] = 9; say $!.defined, @r }; say @a';
}

{
    @out = ();
    my $x = 2; for ((1,$x),) -> ($p, *@r) { try @r[0] = 9; out $!.defined, @r }; out $x;
    is @out.join('~'), 'False[9]~2', 'my $x = 2; for ((1,$x),) -> ($p, *@r) { try @r[0] = 9; say $!.defined, @r }; say $x';
}

{
    @out = ();
    sub f(($p, *@r)) { try @r[0] = 9; out $!.defined, @r }; f((1,2));
    is @out.join('~'), 'True[2]', 'sub f(($p, *@r)) { try @r[0] = 9; say $!.defined, @r }; f((1,2))';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r[0] = 9; out $!.defined, @r }; f((1,2));
    is @out.join('~'), 'True[2]', 'sub f([$p, *@r]) { try @r[0] = 9; say $!.defined, @r }; f((1,2))';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r[0] = 9; out $!.defined, @r }; f([1,2]);
    is @out.join('~'), 'False[9]', 'sub f([$p, *@r]) { try @r[0] = 9; say $!.defined, @r }; f([1,2])';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r[0]++; out $!.defined, @r }; f([1,2]);
    is @out.join('~'), 'False[3]', 'sub f([$p, *@r]) { try @r[0]++; say $!.defined, @r }; f([1,2])';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r.push(5); out $!.defined, @r }; f([1,2]);
    is @out.join('~'), 'False[2 5]', 'sub f([$p, *@r]) { try @r.push(5); say $!.defined, @r }; f([1,2])';
}

{
    @out = ();
    sub f([$p, *@r]) { try @r = 5,6; out $!.defined, @r }; f([1,2]);
    is @out.join('~'), 'False[5 6]', 'sub f([$p, *@r]) { try @r = 5,6; say $!.defined, @r }; f([1,2])';
}

{
    @out = ();
    sub f([$p, *@r]) { my @q = @r; @q[0] = 4; out @q }; f([1,2]);
    is @out.join('~'), '[4]', 'sub f([$p, *@r]) { my @q = @r; @q[0] = 4; say @q }; f([1,2])';
}

{
    @out = ();
    my ($p, *@r) = 1, 2, 3; @r[0] = 9; out @r;
    is @out.join('~'), '[9 3]', 'my ($p, *@r) = 1, 2, 3; @r[0] = 9; say @r';
}

{
    @out = ();
    my ($p, @r) := (1, [2, 3]); try @r[0] = 9; out $!.defined, @r;
    is @out.join('~'), 'False[9 3]', 'my ($p, @r) := (1, [2, 3]); try @r[0] = 9; say $!.defined, @r';
}

{
    @out = ();
    sub f(|c($p, *@r)) { try @r[0] = 9; out $!.defined, @r }; f(1,2);
    is @out.join('~'), 'True[2]', 'sub f(|c($p, *@r)) { try @r[0] = 9; say $!.defined, @r }; f(1,2)';
}

{
    @out = ();
    sub f(|c(:$a is raw)) { try $a = 9; out $!.defined, $a }; f(:a(1));
    is @out.join('~'), 'True1', 'sub f(|c(:$a is raw)) { try $a = 9; say $!.defined, $a }; f(:a(1))';
}

{
    @out = ();
    ((1,2),).map(-> ($a is raw, $b) { try $a = 9; out $!.defined, $a }).eager;
    is @out.join('~'), 'True1', '((1,2),).map(-> ($a is raw, $b) { try $a = 9; say $!.defined, $a }).eager';
}

{
    @out = ();
    given (1,2) -> ($a is raw, $b) { try $a = 9; out $!.defined, $a };
    is @out.join('~'), 'True1', 'given (1,2) -> ($a is raw, $b) { try $a = 9; say $!.defined, $a }';
}

{
    @out = ();
    -> ($a is raw, $b) { try $a = 9; out $!.defined, $a }((1,2));
    is @out.join('~'), 'True1', '-> ($a is raw, $b) { try $a = 9; say $!.defined, $a }((1,2))';
}

{
    @out = ();
    -> [$p, *@r] { try @r[0] = 9; out $!.defined, @r }((1,2));
    is @out.join('~'), 'True[2]', '-> [$p, *@r] { try @r[0] = 9; say $!.defined, @r }((1,2))';
}

{
    @out = ();
    for ((1,(2,3)),) -> ($a, ($b is raw, $c)) { try $b = 9; out $!.defined, $b };
    is @out.join('~'), 'True2', 'for ((1,(2,3)),) -> ($a, ($b is raw, $c)) { try $b = 9; say $!.defined, $b }';
}

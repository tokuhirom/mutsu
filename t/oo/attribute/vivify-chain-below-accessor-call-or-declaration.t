use Test;

# A chain of subscripts below an accessor, a call, a parenthesized element or a
# declaration that holds nothing yet makes its levels there (#25518).

plan 55;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class V1 { has $.x is rw }; my $o = V1.new; my $r := $o.x<a>; $r.push(3); out $o.x;
    is @out.join('~'), '{a => [3]}', 'my class V1 { has $.x is rw }; my $o = V1.new; my $r := $o.x<a>; $r.push(3); say $o.x';
}

{
    @out = ();
    my class V2 { has $.x is rw }; my $o = V2.new; my $r := $o.x<a><b>; $r = 3; out $o.x;
    is @out.join('~'), '{a => {b => 3}}', 'my class V2 { has $.x is rw }; my $o = V2.new; my $r := $o.x<a><b>; $r = 3; say $o.x';
}

{
    @out = ();
    my class V3 { has $.x is rw }; my $o = V3.new; $o.x<a>.push(3); out $o.x;
    is @out.join('~'), '{a => [3]}', 'my class V3 { has $.x is rw }; my $o = V3.new; $o.x<a>.push(3); say $o.x';
}

{
    @out = ();
    my class V4 { has $.x is rw }; my $o = V4.new; $o.x<a><b>.push(3); out $o.x;
    is @out.join('~'), '{a => {b => [3]}}', 'my class V4 { has $.x is rw }; my $o = V4.new; $o.x<a><b>.push(3); say $o.x';
}

{
    @out = ();
    my class V5 { has $.x is rw }; my $o = V5.new; $o.x[1][2].push(3); out $o.x;
    is @out.join('~'), '[(Any) [(Any) (Any) [3]]]', 'my class V5 { has $.x is rw }; my $o = V5.new; $o.x[1][2].push(3); say $o.x';
}

{
    @out = ();
    my class V6 { has $.x is rw }; my $o = V6.new; $o.x.push(3); out $o.x;
    is @out.join('~'), '[3]', 'my class V6 { has $.x is rw }; my $o = V6.new; $o.x.push(3); say $o.x';
}

{
    @out = ();
    my class V7 { has $.x }; my $o = V7.new; try $o.x<a><b>.push(3); out $!.^name; out $o.x;
    is @out.join('~'), 'X::Assignment::RO~(Any)', 'my class V7 { has $.x }; my $o = V7.new; try $o.x<a><b>.push(3); say $!.^name; say $o.x';
}

{
    @out = ();
    my class V8 { has $.x }; my $o = V8.new; try $o.x<a>.push(3); out $!.^name; out $o.x;
    is @out.join('~'), 'X::Assignment::RO~(Any)', 'my class V8 { has $.x }; my $o = V8.new; try $o.x<a>.push(3); say $!.^name; say $o.x';
}

{
    @out = ();
    my class V9 { has %.x }; my $o = V9.new; $o.x<a><b>.push(3); out $o.x;
    is @out.join('~'), '{a => {b => [3]}}', 'my class V9 { has %.x }; my $o = V9.new; $o.x<a><b>.push(3); say $o.x';
}

{
    @out = ();
    my class W1 { has @.x }; my $o = W1.new; $o.x[1]<b>.push(3); out $o.x;
    is @out.join('~'), '[(Any) {b => [3]}]', 'my class W1 { has @.x }; my $o = W1.new; $o.x[1]<b>.push(3); say $o.x';
}

{
    @out = ();
    my class W2 { has Hash $.x is rw }; my $o = W2.new; $o.x<a><b>.push(3); out $o.x;
    is @out.join('~'), '{a => {b => [3]}}', 'my class W2 { has Hash $.x is rw }; my $o = W2.new; $o.x<a><b>.push(3); say $o.x';
}

{
    @out = ();
    my class W3 { has $.x is rw }; my $o = W3.new; $o.x<a><b>.append(3, 4); out $o.x;
    is @out.join('~'), '{a => {b => [3 4]}}', 'my class W3 { has $.x is rw }; my $o = W3.new; $o.x<a><b>.append(3, 4); say $o.x';
}

{
    @out = ();
    my class W4 { has $.x is rw }; my $o = W4.new; $o.x<a><b>.unshift(3); $o.x<a><b>.push(4); out $o.x;
    is @out.join('~'), '{a => {b => [3 4]}}', 'my class W4 { has $.x is rw }; my $o = W4.new; $o.x<a><b>.unshift(3); $o.x<a><b>.push(4); say $o.x';
}

{
    @out = ();
    my class W5 { has $.x is rw }; my $o = W5.new; $o.x<a><b>++; $o.x<a><c> += 2; $o.x<a><d> //= 4; out $o.x<a>.sort;
    is @out.join('~'), '(b => 1 c => 2 d => 4)', 'my class W5 { has $.x is rw }; my $o = W5.new; $o.x<a><b>++; $o.x<a><c> += 2; $o.x<a><d> //= 4; say ';
}

{
    @out = ();
    my class W6 { has $.x is rw }; my $o = W6.new; for $o.x<a><b> { $_ = 3 }; out $o.x;
    is @out.join('~'), '{a => {b => 3}}', 'my class W6 { has $.x is rw }; my $o = W6.new; for $o.x<a><b> { $_ = 3 }; say $o.x';
}

{
    @out = ();
    my class W7 { has $.x is rw }; my $o = W7.new; sub f($p is rw) { $p = 3 }; f($o.x<a><b>); out $o.x;
    is @out.join('~'), '{a => {b => 3}}', 'my class W7 { has $.x is rw }; my $o = W7.new; sub f($p is rw) { $p = 3 }; f($o.x<a><b>); say $o.x';
}

{
    @out = ();
    my class W8 { has $.x is rw }; my $o = W8.new; out $o.x<a><b>.elems; out $o.x;
    is @out.join('~'), '1~(Any)', 'my class W8 { has $.x is rw }; my $o = W8.new; say $o.x<a><b>.elems; say $o.x';
}

{
    @out = ();
    my $x; sub f1 is rw { $x }; f1()<a><b>.push(3); out $x;
    is @out.join('~'), '{a => {b => [3]}}', 'my $x; sub f1 is rw { $x }; f1()<a><b>.push(3); say $x';
}

{
    @out = ();
    my $x; sub f2 is rw { $x }; f2<a>.push(3) if 0; f2()<a>.push(3); out $x;
    is @out.join('~'), '{a => [3]}', 'my $x; sub f2 is rw { $x }; f2<a>.push(3) if 0; f2()<a>.push(3); say $x';
}

{
    @out = ();
    my $x; sub f3 is rw { $x }; my $r := f3()<a><b>; $r = 1; out $x;
    is @out.join('~'), '{a => {b => 1}}', 'my $x; sub f3 is rw { $x }; my $r := f3()<a><b>; $r = 1; say $x';
}

{
    @out = ();
    my $x; my $c = sub () is rw { $x }; $c()<a><b>.push(3); out $x;
    is @out.join('~'), '{a => {b => [3]}}', 'my $x; my $c = sub () is rw { $x }; $c()<a><b>.push(3); say $x';
}

{
    @out = ();
    my @a; (@a[0])[1]<b>.push(2); out @a;
    is @out.join('~'), '[[(Any) {b => [2]}]]', 'my @a; (@a[0])[1]<b>.push(2); say @a';
}

{
    @out = ();
    my @a; (@a[0])<b>.push(2); out @a;
    is @out.join('~'), '[{b => [2]}]', 'my @a; (@a[0])<b>.push(2); say @a';
}

{
    @out = ();
    my $x; ($x)<a><b>.push(2); out $x;
    is @out.join('~'), '{a => {b => [2]}}', 'my $x; ($x)<a><b>.push(2); say $x';
}

{
    @out = ();
    my $x; ($x)[1].push(2); out $x;
    is @out.join('~'), '[(Any) [2]]', 'my $x; ($x)[1].push(2); say $x';
}

{
    @out = ();
    my class X1 { has $.x is rw }; my $o = X1.new; my $r = 5; $o.x<a><b> := $r; $r++; out $o.x;
    is @out.join('~'), '{a => {b => 6}}', 'my class X1 { has $.x is rw }; my $o = X1.new; my $r = 5; $o.x<a><b> := $r; $r++; say $o.x';
}

{
    @out = ();
    my class X2 { has $.x is rw }; my $o = X2.new; my $r = 5; $o.x<a> := $r; $r++; out $o.x;
    is @out.join('~'), '{a => 6}', 'my class X2 { has $.x is rw }; my $o = X2.new; my $r = 5; $o.x<a> := $r; $r++; say $o.x';
}

{
    @out = ();
    my $x; sub f4 is rw { $x }; my $r = 5; f4()<a><b> := $r; $r++; out $x;
    is @out.join('~'), '{a => {b => 6}}', 'my $x; sub f4 is rw { $x }; my $r = 5; f4()<a><b> := $r; $r++; say $x';
}

{
    @out = ();
    my $x; sub f5 is rw { $x }; my $r = 5; f5()<a> := $r; $r++; out $x;
    is @out.join('~'), '{a => 6}', 'my $x; sub f5 is rw { $x }; my $r = 5; f5()<a> := $r; $r++; say $x';
}

{
    @out = ();
    my $x; (my $z := $x)<a><b> = 1; out $x;
    is @out.join('~'), '{a => {b => 1}}', 'my $x; (my $z := $x)<a><b> = 1; say $x';
}

{
    @out = ();
    my $x; (my $z := $x)<a> = 1; out $x;
    is @out.join('~'), '{a => 1}', 'my $x; (my $z := $x)<a> = 1; say $x';
}

{
    @out = ();
    my $x; (my $z = $x)<a><b> = 1; out $x;
    is @out.join('~'), '(Any)', 'my $x; (my $z = $x)<a><b> = 1; say $x';
}

{
    @out = ();
    my $x; (my $z)<a><b> = 1; out $z;
    is @out.join('~'), '{a => {b => 1}}', 'my $x; (my $z)<a><b> = 1; say $z';
}

{
    @out = ();
    my $x; ($x)<a><b> := 3; out $x;
    is @out.join('~'), '{a => {b => 3}}', 'my $x; ($x)<a><b> := 3; say $x';
}

{
    @out = ();
    my @a; (@a[1])<a><b> := 3; out @a;
    is @out.join('~'), '[(Any) {a => {b => 3}}]', 'my @a; (@a[1])<a><b> := 3; say @a';
}

{
    @out = ();
    my @a; my $r = 2; (@a[1])<a> := $r; $r++; out @a;
    is @out.join('~'), '[(Any) {a => 3}]', 'my @a; my $r = 2; (@a[1])<a> := $r; $r++; say @a';
}

{
    @out = ();
    my class X3 { has $.x is rw }; my @o = X3.new; @o[0].x<a><b>.push(3); @o[0].x<a><c> = 4; out @o[0].x<a>.sort;
    is @out.join('~'), '(b => [3] c => 4)', 'my class X3 { has $.x is rw }; my @o = X3.new; @o[0].x<a><b>.push(3); @o[0].x<a><c> = 4; say @o[0].x';
}

{
    @out = ();
    my class X4 { has $.x is rw; method m { self.x<a><b>.push(1); self.x<a><c> = 2; out $!x<a>.sort } }; X4.new.m;
    is @out.join('~'), '(b => [1] c => 2)', 'my class X4 { has $.x is rw; method m { self.x<a><b>.push(1); self.x<a><c> = 2; say $!x<a>.sort } };';
}

{
    @out = ();
    my class X5 { has $.x is rw; method m { $.x<a><b>.push(1); $!x<a><c> = 2; out $!x<a>.sort } }; X5.new.m;
    is @out.join('~'), '(b => [1] c => 2)', 'my class X5 { has $.x is rw; method m { $.x<a><b>.push(1); $!x<a><c> = 2; say $!x<a>.sort } }; X5.ne';
}

{
    @out = ();
    my $x; sub f6 is rw { $x }; f6()<a><b>.=push(3) if 0; f6()<a> .= new if 0; out $x;
    is @out.join('~'), '(Any)', 'my $x; sub f6 is rw { $x }; f6()<a><b>.=push(3) if 0; f6()<a> .= new if 0; say $x';
}

{
    @out = ();
    my @a; sub g2 { @a }; my $r = 1; g2()[1] := $r; $r++; out @a;
    is @out.join('~'), '[(Any) 2]', 'my @a; sub g2 { @a }; my $r = 1; g2()[1] := $r; $r++; say @a';
}

{
    @out = ();
    my %a; sub g3 { %a }; my $r = 1; g3()<a> := $r; $r++; out %a;
    is @out.join('~'), '{a => 2}', 'my %a; sub g3 { %a }; my $r = 1; g3()<a> := $r; $r++; say %a';
}

{
    @out = ();
    my %a; sub g4 { %a }; my $r = 1; g4()<a><b> := $r; $r++; out %a;
    is @out.join('~'), '{a => {b => 2}}', 'my %a; sub g4 { %a }; my $r = 1; g4()<a><b> := $r; $r++; say %a';
}

{
    @out = ();
    my $n = 0; my %a; sub g7 { $n++; %a }; g7()<a><b> := 1; g7()<c> := 2; out $n, %a.sort;
    is @out.join('~'), '2(a => {b => 1} c => 2)', 'my $n = 0; my %a; sub g7 { $n++; %a }; g7()<a><b> := 1; g7()<c> := 2; say $n, %a.sort';
}

{
    @out = ();
    my @a = [1,2],; (@a[0])[1] := 7; out @a;
    is @out.join('~'), '[[1 7]]', 'my @a = [1,2],; (@a[0])[1] := 7; say @a';
}

{
    @out = ();
    my @a = [1,2],; my $r = 3; (@a[0])[1] := $r; $r++; out @a;
    is @out.join('~'), '[[1 4]]', 'my @a = [1,2],; my $r = 3; (@a[0])[1] := $r; $r++; say @a';
}

{
    @out = ();
    my $x; (my $z = $x)<a> := 3; out $z, $x;
    is @out.join('~'), '{a => 3}(Any)', 'my $x; (my $z = $x)<a> := 3; say $z, $x';
}

{
    @out = ();
    my $x; (my $z := $x)<a> := 3; out $z, $x;
    is @out.join('~'), '{a => 3}{a => 3}', 'my $x; (my $z := $x)<a> := 3; say $z, $x';
}

{
    @out = ();
    my $x; (my $z := $x)[1][2] = 3; out $z, $x;
    is @out.join('~'), '[(Any) [(Any) (Any) 3]][(Any) [(Any) (Any) 3]]', 'my $x; (my $z := $x)[1][2] = 3; say $z, $x';
}

{
    @out = ();
    (my Hash $z)<a><b> = 3; out $z;
    is @out.join('~'), '{a => {b => 3}}', '(my Hash $z)<a><b> = 3; say $z';
}

{
    @out = ();
    (my %h)<a><b> = 3; out %h;
    is @out.join('~'), '{a => {b => 3}}', '(my %h)<a><b> = 3; say %h';
}

{
    @out = ();
    (my @h)[1]<b> = 3; out @h;
    is @out.join('~'), '[(Any) {b => 3}]', '(my @h)[1]<b> = 3; say @h';
}

{
    @out = ();
    my $x; (my $z := $x)<a><b>.push(1); out $x;
    is @out.join('~'), '{a => {b => [1]}}', 'my $x; (my $z := $x)<a><b>.push(1); say $x';
}

{
    @out = ();
    my $x; (my $z := $x)<a>.push(1); out $x;
    is @out.join('~'), '{a => [1]}', 'my $x; (my $z := $x)<a>.push(1); say $x';
}

{
    @out = ();
    my $x; out ((my $z := $x)<a><b> = 1); out $x;
    is @out.join('~'), '1~{a => {b => 1}}', 'my $x; say ((my $z := $x)<a><b> = 1); say $x';
}

use Test;

# [+]=, mod= and (|)= assign one item, also in an argument without parentheses

plan 71;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class C { has $!x = 1; method m { $!x [+]= 3; self.n($!x [+]= 1, 5); $!x }; method n($a,$b) { out $a,$b } }; out C.new.m;
    is @out.join('~'), '55~5', 'my class C { has $!x = 1; method m { $!x [+]= 3; self.n($!x [+]= 1, 5); $!x }; method n($a,$b) { say';
}

{
    @out = ();
    my $v = 1; my class O { method o($x) { out $x } }; O.o: $v [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; my class O { method o($x) { say $x } }; O.o: $v [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; my class O { method o(|c) { out c.elems } }; O.o: $v [+]= 3, 4; out $v;
    is @out.join('~'), '2~4', 'my $v = 1; my class O { method o(|c) { say c.elems } }; O.o: $v [+]= 3, 4; say $v';
}

{
    @out = ();
    my $v = 1; my @l = ($v [+]= 3, 4); out $v, @l;
    is @out.join('~'), '4[4 4]', 'my $v = 1; my @l = ($v [+]= 3, 4); say $v, @l';
}

{
    @out = ();
    my $v = 1; my @r; push @r, $v [+]= 3; out $v, @r;
    is @out.join('~'), '4[4]', 'my $v = 1; my @r; push @r, $v [+]= 3; say $v, @r';
}

{
    @out = ();
    my $v = 1; out $v [+]= 3, 4; out $v;
    is @out.join('~'), '44~4', 'my $v = 1; say $v [+]= 3, 4; say $v';
}

{
    @out = ();
    my $v = 1; sub f { return $v [R-]= 3 }; out f; out $v;
    is @out.join('~'), '2~2', 'my $v = 1; sub f { return $v [R-]= 3 }; say f; say $v';
}

{
    @out = ();
    my $v = 1; sub f() is rw { $v }; sub o($x) { out $x }; o f() [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; sub f() is rw { $v }; sub o($x) { say $x }; o f() [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my class C { method m() is rw { $v } }; my $s = C.new; o $s.m [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; sub o($x) { say $x }; my class C { method m() is rw { $v } }; my $s = C.new; o $s.m [+]= ';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my class C { method m() is rw { $v } }; my $s = C.new; o $s.m [R-]= 3; out $v;
    is @out.join('~'), '2~2', 'my $v = 1; sub o($x) { say $x }; my class C { method m() is rw { $v } }; my $s = C.new; o $s.m [R-]=';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my $s = sub ($x) is rw { $v }; o $s(1) += 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; sub o($x) { say $x }; my $s = sub ($x) is rw { $v }; o $s(1) += 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my $s = sub ($x) is rw { $v }; o $s(1) [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; sub o($x) { say $x }; my $s = sub ($x) is rw { $v }; o $s(1) [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my $s = sub ($x) is rw { $v }; o $s(1) [R-]= 3; out $v;
    is @out.join('~'), '2~2', 'my $v = 1; sub o($x) { say $x }; my $s = sub ($x) is rw { $v }; o $s(1) [R-]= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; my $s = sub ($x) is rw { $v }; o $s(1) max= 3; out $v;
    is @out.join('~'), '3~3', 'my $v = 1; sub o($x) { say $x }; my $s = sub ($x) is rw { $v }; o $s(1) max= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; o $v [+]= 3; out $v;
    is @out.join('~'), '4~4', 'my $v = 1; sub o($x) { say $x }; o $v [+]= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; o $v [R-]= 3; out $v;
    is @out.join('~'), '2~2', 'my $v = 1; sub o($x) { say $x }; o $v [R-]= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o($x) { out $x }; o $v max= 3; out $v;
    is @out.join('~'), '3~3', 'my $v = 1; sub o($x) { say $x }; o $v max= 3; say $v';
}

{
    @out = ();
    my $v = 1; sub o(|c) { out c.elems }; o $v [+] 3, 4; out $v;
    is @out.join('~'), '2~1', 'my $v = 1; sub o(|c) { say c.elems }; o $v [+] 3, 4; say $v';
}

{
    @out = ();
    my $v = 1; sub o(|c) { out c.elems }; o $v [+]= 3 and out "x"; out $v;
    is @out.join('~'), '1~4', 'my $v = 1; sub o(|c) { say c.elems }; o $v [+]= 3 and say "x"; say $v';
}

{
    @out = ();
    my $v = 1; sub o(|c) { out c.elems }; o $v [+]= 3 if 1; out $v;
    is @out.join('~'), '1~4', 'my $v = 1; sub o(|c) { say c.elems }; o $v [+]= 3 if 1; say $v';
}

{
    @out = ();
    my $v = 1; sub o(|c) { out c.elems }; o 7, $v [+]= 3, 4; out $v;
    is @out.join('~'), '3~4', 'my $v = 1; sub o(|c) { say c.elems }; o 7, $v [+]= 3, 4; say $v';
}

{
    @out = ();
    my $v = 1; sub o(|c) { out c.elems }; o [+] 3, 4; out $v;
    is @out.join('~'), '1~1', 'my $v = 1; sub o(|c) { say c.elems }; o [+] 3, 4; say $v';
}

{
    @out = ();
    my $v = 7; $v [+]= 3 if 1; out $v;
    is @out.join('~'), '10', 'my $v = 7; $v [+]= 3 if 1; say $v';
}

{
    @out = ();
    my $v = 7; if $v [==] 7 { out 1 };
    is @out.join('~'), '1', 'my $v = 7; if $v [==] 7 { say 1 }';
}

{
    @out = ();
    my $v = 7; my $z = $v [+]= 3 ?? 1 !! 2; out $v, $z;
    is @out.join('~'), '88', 'my $v = 7; my $z = $v [+]= 3 ?? 1 !! 2; say $v, $z';
}

{
    @out = ();
    my $v = 7; my %h; %h<a> = $v [+]= 3; out $v, %h;
    is @out.join('~'), '10{a => 10}', 'my $v = 7; my %h; %h<a> = $v [+]= 3; say $v, %h';
}

{
    @out = ();
    my $v = 7; my &f = { $_ [+]= 3 }; f($v); out $v;
    is @out.join('~'), '10', 'my $v = 7; my &f = { $_ [+]= 3 }; f($v); say $v';
}

{
    @out = ();
    my $v = 7; my @z = $v [+]= 3, 4; out $v, @z;
    is @out.join('~'), '10[10 4]', 'my $v = 7; my @z = $v [+]= 3, 4; say $v, @z';
}

{
    @out = ();
    my $v = 7; my @z; @z = $v [+]= 3, 4; out $v, @z;
    is @out.join('~'), '10[10 4]', 'my $v = 7; my @z; @z = $v [+]= 3, 4; say $v, @z';
}

{
    @out = ();
    my $v = 7; out "$v [+]= 3"; out $v;
    is @out.join('~'), '7 [+]= 3~7', 'my $v = 7; say "$v [+]= 3"; say $v';
}

{
    @out = ();
    my $v = 7; out $v [!==] 7;
    is @out.join('~'), 'False', 'my $v = 7; say $v [!==] 7';
}

{
    @out = ();
    my $v = 7; out $v [!=] 7;
    is @out.join('~'), 'False', 'my $v = 7; say $v [!=] 7';
}

{
    @out = ();
    my $v = 7; out $v [+] 3, 4; out $v;
    is @out.join('~'), '104~7', 'my $v = 7; say $v [+] 3, 4; say $v';
}

{
    @out = ();
    my $v = 7; out $v [==] 7, $v [<=] 7, $v [>=] 7;
    is @out.join('~'), 'TrueTrueTrue', 'my $v = 7; say $v [==] 7, $v [<=] 7, $v [>=] 7';
}

{
    @out = ();
    my $v = 7; out ($v [+] 3), 4; out $v;
    is @out.join('~'), '104~7', 'my $v = 7; say ($v [+] 3), 4; say $v';
}

{
    @out = ();
    my $v = 7; out 1 + ($v [+]= 3); out $v;
    is @out.join('~'), '11~10', 'my $v = 7; say 1 + ($v [+]= 3); say $v';
}

{
    @out = ();
    my $v = 7; out [$v [+]= 3, 4]; out $v;
    is @out.join('~'), '[10 4]~10', 'my $v = 7; say [$v [+]= 3, 4]; say $v';
}

{
    @out = ();
    my $v = 7; out so $v [+]= 3; out $v;
    is @out.join('~'), 'True~10', 'my $v = 7; say so $v [+]= 3; say $v';
}

{
    @out = ();
    my $v = 7; out {a => ($v [+]= 3)}; out $v;
    is @out.join('~'), '{a => 10}~10', 'my $v = 7; say {a => ($v [+]= 3)}; say $v';
}

{
    @out = ();
    my %h; %h<a> [~]= "x" for ^3; out %h;
    is @out.join('~'), '{a => xxx}', 'my %h; %h<a> [~]= "x" for ^3; say %h';
}

{
    @out = ();
    my %v; sub o(|c) { out c.elems }; o %v<a> [//]= 3, 4; out %v;
    is @out.join('~'), '2~{a => 3}', 'my %v; sub o(|c) { say c.elems }; o %v<a> [//]= 3, 4; say %v';
}

{
    @out = ();
    my %v; sub o(|c) { out c.elems }; o %v<a> [R//]= 3, 4; out %v;
    is @out.join('~'), '2~{a => 3}', 'my %v; sub o(|c) { say c.elems }; o %v<a> [R//]= 3, 4; say %v';
}

{
    @out = ();
    my @a = [1,2],; out @a[0] [==] 2;
    is @out.join('~'), 'True', 'my @a = [1,2],; say @a[0] [==] 2';
}

{
    @out = ();
    my @v = 1,2; my @l = (@v [Z+]= 3, 4); out @v, @l;
    is @out.join('~'), '[4 6][4 6]', 'my @v = 1,2; my @l = (@v [Z+]= 3, 4); say @v, @l';
}

{
    @out = ();
    my @v = 1,2; sub o(|c) { out c.elems }; o @v [+]= 3, 4; out @v;
    is @out.join('~'), '2~[5]', 'my @v = 1,2; sub o(|c) { say c.elems }; o @v [+]= 3, 4; say @v';
}

{
    @out = ();
    my @v = 1,2; sub o(|c) { out c.elems }; o @v [X+]= 3, 4; out @v;
    is @out.join('~'), '1~[4 5 5 6]', 'my @v = 1,2; sub o(|c) { say c.elems }; o @v [X+]= 3, 4; say @v';
}

{
    @out = ();
    my @v = 1,2; sub o(|c) { out c.elems }; o @v [Z+]= 3, 4; out @v;
    is @out.join('~'), '1~[4 6]', 'my @v = 1,2; sub o(|c) { say c.elems }; o @v [Z+]= 3, 4; say @v';
}

{
    @out = ();
    my @v = 1,2; sub o(|c) { out c.elems }; o @v[0] [+]= 3 + 1, 4; out @v;
    is @out.join('~'), '2~[5 2]', 'my @v = 1,2; sub o(|c) { say c.elems }; o @v[0] [+]= 3 + 1, 4; say @v';
}

{
    @out = ();
    my @v = 1; my class O { method o($x) { out $x } }; O.o: @v[0] [+]= 3; out @v;
    is @out.join('~'), '4~[4]', 'my @v = 1; my class O { method o($x) { say $x } }; O.o: @v[0] [+]= 3; say @v';
}

{
    @out = ();
    my @v = 1; my @l = (@v[0] [+]= 3, 4); out @v, @l;
    is @out.join('~'), '[4][4 4]', 'my @v = 1; my @l = (@v[0] [+]= 3, 4); say @v, @l';
}

{
    @out = ();
    my @v = 1; my @l = (@v[0] [R-]= 3, 4); out @v, @l;
    is @out.join('~'), '[2][2 4]', 'my @v = 1; my @l = (@v[0] [R-]= 3, 4); say @v, @l';
}

{
    @out = ();
    my @v = 1; my @l = (@v[0] [Rmin]= 3, 4); out @v, @l;
    is @out.join('~'), '[1][1 4]', 'my @v = 1; my @l = (@v[0] [Rmin]= 3, 4); say @v, @l';
}

{
    @out = ();
    my @v = 1; my @l = (@v[0] [max]= 3, 4); out @v, @l;
    is @out.join('~'), '[3][3 4]', 'my @v = 1; my @l = (@v[0] [max]= 3, 4); say @v, @l';
}

{
    @out = ();
    my @v = 1; my @r; push @r, @v[0] [+]= 3; out @v, @r;
    is @out.join('~'), '[4][4]', 'my @v = 1; my @r; push @r, @v[0] [+]= 3; say @v, @r';
}

{
    @out = ();
    my @v = 1; out @v[0] [+]= 3, 4; out @v;
    is @out.join('~'), '44~[4]', 'my @v = 1; say @v[0] [+]= 3, 4; say @v';
}

{
    @out = ();
    my @v = 1; sub f { return @v[0] [+]= 3 }; out f; out @v;
    is @out.join('~'), '4~[4]', 'my @v = 1; sub f { return @v[0] [+]= 3 }; say f; say @v';
}

{
    @out = ();
    my @v = 1; sub o($x) { out $x }; o @v[0] [+]= 3; out @v;
    is @out.join('~'), '4~[4]', 'my @v = 1; sub o($x) { say $x }; o @v[0] [+]= 3; say @v';
}

{
    @out = ();
    my @v = 1; sub o($x) { out $x }; o @v[0] [R-]= 3; out @v;
    is @out.join('~'), '2~[2]', 'my @v = 1; sub o($x) { say $x }; o @v[0] [R-]= 3; say @v';
}

{
    @out = ();
    my @v = 1; sub o($x,$y) { out $x,$y }; o @v[0] [+]= 3, 4; out @v;
    is @out.join('~'), '44~[4]', 'my @v = 1; sub o($x,$y) { say $x,$y }; o @v[0] [+]= 3, 4; say @v';
}

{
    @out = ();
    my @v = 7; @v [X+]= 30, 4; out @v;
    is @out.join('~'), '[37 11]', 'my @v = 7; @v [X+]= 30, 4; say @v';
}

{
    @out = ();
    my @v = 7; @v [Z+]= 30, 4; out @v;
    is @out.join('~'), '[37]', 'my @v = 7; @v [Z+]= 30, 4; say @v';
}

{
    @out = ();
    sub o(|c) { out c.elems }; my $v = 7; o $v mod= 3, 4; out $v;
    is @out.join('~'), '2~1', 'sub o(|c) { say c.elems }; my $v = 7; o $v mod= 3, 4; say $v';
}

# The list after the assignment is the value of a block here, as it would be
# a useless use in a statement.
sub infix:<foo>($a, $b) { $a * 10 + $b }
{ my $v = 7; my @l = do { $v [+]= 3, 4 }; is-deeply ($v, @l.List), (10, (10, 4)), '$v [+]= 3, 4' }
{ my $v = 7; my @l = do { $v [R-]= 3, 4 }; is-deeply ($v, @l.List), (-4, (-4, 4)), '$v [R-]= 3, 4' }
{ my $v = 7; my @l = do { $v mod= 3, 4 }; is-deeply ($v, @l.List), (1, (1, 4)), '$v mod= 3, 4' }
{ my $v = 7; my @l = do { $v foo= 30, 4 }; is-deeply ($v, @l.List), (100, (100, 4)), '$v foo= 30, 4' }
{ my $v = 7; my @l = do { $v [foo]= 30, 4 }; is-deeply ($v, @l.List), (100, (100, 4)), '$v [foo]= 30, 4' }
{ my $v = 7; my @l = do { $v (|)= 30, 4 }; is $v.elems, 2, '$v (|)= 30, 4' }
{ my @v = 7; my @l = do { @v [+]= 30, 4 }; is-deeply @v, [31], '@v [+]= 30, 4' }
{ my @v = 7; my @l = do { @v[0] [+]= 30, 4 }; is-deeply @v, [37], '@v[0] [+]= 30, 4' }
{ my $v = 7; my $r = do { $v [+]= 3 and 4 }; is-deeply ($v, $r), (10, 4), '$v [+]= 3 and 4' }

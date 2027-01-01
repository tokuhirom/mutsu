use Test;

# What EVAL answers is the container its last statement names (#25518).

plan 91;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub f($x is rw) { $x = 5 }; my $y = 1; f(EVAL q/$y/); out $y;
    is @out.join('~'), '5', 'sub f($x is rw) { $x = 5 }; my $y = 1; f(EVAL q/$y/); say $y';
}

{
    @out = ();
    my $y = 1; my $r := EVAL(q/$y/); $r = 5; out $y;
    is @out.join('~'), '5', 'my $y = 1; my $r := EVAL(q/$y/); $r = 5; say $y';
}

{
    @out = ();
    my $y = 1; (EVAL q/$y/) = 5; out $y;
    is @out.join('~'), '5', 'my $y = 1; (EVAL q/$y/) = 5; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y/) = 5; out $y;
    is @out.join('~'), '5', 'my $y = 1; EVAL(q/$y/) = 5; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y/)++; out $y;
    is @out.join('~'), '2', 'my $y = 1; EVAL(q/$y/)++; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y/) += 4; out $y;
    is @out.join('~'), '5', 'my $y = 1; EVAL(q/$y/) += 4; say $y';
}

{
    @out = ();
    my @y = 1,2; EVAL(q/@y[0]/)++; out @y;
    is @out.join('~'), '[2 2]', 'my @y = 1,2; EVAL(q/@y[0]/)++; say @y';
}

{
    @out = ();
    my @y = 1,2; EVAL(q/@y[5]/) = 3; out @y;
    is @out.join('~'), '[1 2 (Any) (Any) (Any) 3]', 'my @y = 1,2; EVAL(q/@y[5]/) = 3; say @y';
}

{
    @out = ();
    my @y = 1,2; out EVAL(q/@y[5]/); out @y;
    is @out.join('~'), '(Any)~[1 2]', 'my @y = 1,2; say EVAL(q/@y[5]/); say @y';
}

{
    @out = ();
    my $y = 1; for EVAL(q/$y/) { $_++ }; out $y;
    is @out.join('~'), '2', 'my $y = 1; for EVAL(q/$y/) { $_++ }; say $y';
}

{
    @out = ();
    my %h; (EVAL q/%h<a>/) = 5; out %h;
    is @out.join('~'), '{a => 5}', 'my %h; (EVAL q/%h<a>/) = 5; say %h';
}

{
    @out = ();
    my %h; out EVAL(q/%h<a>/); out %h;
    is @out.join('~'), '(Any)~{}', 'my %h; say EVAL(q/%h<a>/); say %h';
}

{
    @out = ();
    my %h; my $z = EVAL(q/%h<a>/); $z = 4; out %h;
    is @out.join('~'), '{}', 'my %h; my $z = EVAL(q/%h<a>/); $z = 4; say %h';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $z = 3; $z/) = 5; out $y;
    is @out.join('~'), '1', 'my $y = 1; EVAL(q/my $z = 3; $z/) = 5; say $y';
}

{
    @out = ();
    sub f(\x) { x = 5 }; my $y = 1; f(EVAL q/$y/); out $y;
    is @out.join('~'), '5', 'sub f(\\x) { x = 5 }; my $y = 1; f(EVAL q/$y/); say $y';
}

{
    @out = ();
    my $y = 1; my $z = EVAL(q/$y/); $z = 9; out $y;
    is @out.join('~'), '1', 'my $y = 1; my $z = EVAL(q/$y/); $z = 9; say $y';
}

{
    @out = ();
    my $y = 1; my @z = EVAL(q/$y/), 2; @z[0] = 9; out $y, @z;
    is @out.join('~'), '1[9 2]', 'my $y = 1; my @z = EVAL(q/$y/), 2; @z[0] = 9; say $y, @z';
}

{
    @out = ();
    my $y = 1; my $l = (EVAL(q/$y/), 2); $y = 7; out $l;
    is @out.join('~'), '(7 2)', 'my $y = 1; my $l = (EVAL(q/$y/), 2); $y = 7; say $l';
}

{
    @out = ();
    my $y = 1; out EVAL(q/$y/) + $y++;
    is @out.join('~'), '3', 'my $y = 1; say EVAL(q/$y/) + $y++';
}

{
    @out = ();
    my $y = [1,2]; my @z = EVAL q/$y/; out @z.raku;
    is @out.join('~'), '[[1, 2],]', 'my $y = [1,2]; my @z = EVAL q/$y/; say @z.raku';
}

{
    @out = ();
    my @y = 1,2; my @z = EVAL q/@y/; out @z.raku; EVAL(q/@y/)[0] = 9; out @y;
    is @out.join('~'), '[1, 2]~[9 2]', 'my @y = 1,2; my @z = EVAL q/@y/; say @z.raku; EVAL(q/@y/)[0] = 9; say @y';
}

{
    @out = ();
    my $y = 1; out EVAL(q/$y = 4/); EVAL(q/$y = 4/) = 6; out $y;
    is @out.join('~'), '4~6', 'my $y = 1; say EVAL(q/$y = 4/); EVAL(q/$y = 4/) = 6; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $z := $y; $z/) = 6; out $y;
    is @out.join('~'), '6', 'my $y = 1; EVAL(q/my $z := $y; $z/) = 6; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/($y)/) = 6; out $y;
    is @out.join('~'), '6', 'my $y = 1; EVAL(q/($y)/) = 6; say $y';
}

{
    @out = ();
    my $y = 1; my $w = 2; (EVAL(q/($y, $w)/)) = 6, 7; out $y, $w;
    is @out.join('~'), '67', 'my $y = 1; my $w = 2; (EVAL(q/($y, $w)/)) = 6, 7; say $y, $w';
}

{
    @out = ();
    my $y = 1; my $w = 2; EVAL(q/$y ?? $w !! $y/) = 7; out $y, $w;
    is @out.join('~'), '17', 'my $y = 1; my $w = 2; EVAL(q/$y ?? $w !! $y/) = 7; say $y, $w';
}

{
    @out = ();
    my $y = 1; try { EVAL(q/$y + 1/) = 7 }; out $!.^name; out $y;
    is @out.join('~'), 'X::Assignment::RO~1', 'my $y = 1; try { EVAL(q/$y + 1/) = 7 }; say $!.^name; say $y';
}

{
    @out = ();
    my $y = 1; try { EVAL(q/5/) = 7 }; out $!.^name;
    is @out.join('~'), 'X::Assignment::RO', 'my $y = 1; try { EVAL(q/5/) = 7 }; say $!.^name';
}

{
    @out = ();
    sub f { my $q = 3; EVAL q/$q/ }; out f(); my $r := f(); out $r;
    is @out.join('~'), '3~3', 'sub f { my $q = 3; EVAL q/$q/ }; say f(); my $r := f(); say $r';
}

{
    @out = ();
    sub f is rw { my $q = 3; EVAL q/$q/ }; my $r := f(); $r = 8; out $r;
    is @out.join('~'), '8', 'sub f is rw { my $q = 3; EVAL q/$q/ }; my $r := f(); $r = 8; say $r';
}

{
    @out = ();
    my class A { has $.v is rw = 1 }; my $a = A.new; EVAL(q/$a.v/) = 6; out $a.v;
    is @out.join('~'), '6', 'my class A { has $.v is rw = 1 }; my $a = A.new; EVAL(q/$a.v/) = 6; say $a.v';
}

{
    @out = ();
    my $y = 1; my @a = (1,2).map({ EVAL q/$y/ }); $y = 5; out @a;
    is @out.join('~'), '[1 1]', 'my $y = 1; my @a = (1,2).map({ EVAL q/$y/ }); $y = 5; say @a';
}

{
    @out = ();
    my $y = 1; my $s = (1,2).map({ EVAL q/$y/ }); $y = 5; out $s;
    is @out.join('~'), '(5 5)', 'my $y = 1; my $s = (1,2).map({ EVAL q/$y/ }); $y = 5; say $s';
}

{
    @out = ();
    for 1..3 -> $i { print EVAL(q/$i/) }; out "";
    is @out.join('~'), '123', 'for 1..3 -> $i { print EVAL(q/$i/) }; say ""';
}

{
    @out = ();
    my $y = 1; given EVAL(q/$y/) { $_ = 4 }; out $y;
    is @out.join('~'), '4', 'my $y = 1; given EVAL(q/$y/) { $_ = 4 }; say $y';
}

{
    @out = ();
    my $y = 1; out EVAL(q/$y/).VAR.^name; out EVAL(q/$y/).^name; out EVAL(q/$y/).WHAT;
    is @out.join('~'), 'Scalar~Int~(Int)', 'my $y = 1; say EVAL(q/$y/).VAR.^name; say EVAL(q/$y/).^name; say EVAL(q/$y/).WHAT';
}

{
    @out = ();
    my Int $y = 1; try { EVAL(q/$y/) = "x" }; out $!.^name; out $y;
    is @out.join('~'), 'X::TypeCheck::Assignment~1', 'my Int $y = 1; try { EVAL(q/$y/) = "x" }; say $!.^name; say $y';
}

{
    @out = ();
    my $y = "a"; out EVAL(q/$y/) ~ "b"; out "{EVAL q/$y/}"; out EVAL(q/$y/) eq "a";
    is @out.join('~'), 'ab~a~True', 'my $y = "a"; say EVAL(q/$y/) ~ "b"; say "{EVAL q/$y/}"; say EVAL(q/$y/) eq "a"';
}

{
    @out = ();
    my $y = 3; out [EVAL(q/$y/), EVAL(q/$y/)].raku; out {a => EVAL(q/$y/)}.raku; out (a => EVAL(q/$y/)).raku;
    is @out.join('~'), '[3, 3]~{:a(3)}~:a(3)', 'my $y = 3; say [EVAL(q/$y/), EVAL(q/$y/)].raku; say {a => EVAL(q/$y/)}.raku; say (a => EVAL(q/$y/)).';
}

{
    @out = ();
    my $y; out EVAL(q/$y/).raku; out EVAL(q/$y/) // 4; out EVAL(q/$y/).defined;
    is @out.join('~'), 'Any~4~False', 'my $y; say EVAL(q/$y/).raku; say EVAL(q/$y/) // 4; say EVAL(q/$y/).defined';
}

{
    @out = ();
    my $y = Nil; out EVAL(q/$y/).raku;
    is @out.join('~'), 'Any', 'my $y = Nil; say EVAL(q/$y/).raku';
}

{
    @out = ();
    my $y is default(7); out EVAL(q/$y/); EVAL(q/$y/) = Nil; out $y;
    is @out.join('~'), '7~7', 'my $y is default(7); say EVAL(q/$y/); EVAL(q/$y/) = Nil; say $y';
}

{
    @out = ();
    my $y = 1; state $n = EVAL(q/$y/); $y = 2; out $n;
    is @out.join('~'), '1', 'my $y = 1; state $n = EVAL(q/$y/); $y = 2; say $n';
}

{
    @out = ();
    my $y = 1; my $c = { EVAL q/$y/ }; $c() = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; my $c = { EVAL q/$y/ }; $c() = 4; say $y';
}

{
    @out = ();
    my $y = 1; if EVAL(q/$y/) { out "t" }; out EVAL(q/$y/) ?? 1 !! 0; out !EVAL(q/$y/);
    is @out.join('~'), 't~1~False', 'my $y = 1; if EVAL(q/$y/) { say "t" }; say EVAL(q/$y/) ?? 1 !! 0; say !EVAL(q/$y/)';
}

{
    @out = ();
    my $*d = 1; EVAL(q/$*d/) = 5; out $*d;
    is @out.join('~'), '5', 'my $*d = 1; EVAL(q/$*d/) = 5; say $*d';
}

{
    @out = ();
    my $y = 1; sub f is rw { $y }; state $n = f(); $y = 2; out $n; $n = 5; out $y;
    is @out.join('~'), '1~2', 'my $y = 1; sub f is rw { $y }; state $n = f(); $y = 2; say $n; $n = 5; say $y';
}

{
    @out = ();
    my $y = 1; my class A { has $.v is rw = 1 }; my $a = A.new; state $n = $a.v; $a.v = 3; out $n;
    is @out.join('~'), '1', 'my $y = 1; my class A { has $.v is rw = 1 }; my $a = A.new; state $n = $a.v; $a.v = 3; say $n';
}

{
    @out = ();
    my $y = 1; my $w = 2; (EVAL q/$y, $w/) = 6, 7; out $y, $w;
    is @out.join('~'), '67', 'my $y = 1; my $w = 2; (EVAL q/$y, $w/) = 6, 7; say $y, $w';
}

{
    @out = ();
    sub g { my $y = 1; my $w = 2; EVAL(q/($y, $w)/) = 6, 7; out $y, $w; $y++; out $y }; g; g;
    is @out.join('~'), '67~7~67~7', 'sub g { my $y = 1; my $w = 2; EVAL(q/($y, $w)/) = 6, 7; say $y, $w; $y++; say $y }; g; g';
}

{
    @out = ();
    my $y = 1; my $c = { $y }; EVAL(q/$y/) = 6; out $c(); $y = 8; out $c();
    is @out.join('~'), '6~8', 'my $y = 1; my $c = { $y }; EVAL(q/$y/) = 6; say $c(); $y = 8; say $c()';
}

{
    @out = ();
    my $y = 1; my $c = { $y }; my $r := EVAL(q/$y/); $y = 8; out $r, $c(); $r = 3; out $c(), $y;
    is @out.join('~'), '88~33', 'my $y = 1; my $c = { $y }; my $r := EVAL(q/$y/); $y = 8; say $r, $c(); $r = 3; say $c(), $y';
}

{
    @out = ();
    sub g($p is copy) { EVAL(q/$p/) = 3; out $p }; g(1);
    is @out.join('~'), '3', 'sub g($p is copy) { EVAL(q/$p/) = 3; say $p }; g(1)';
}

{
    @out = ();
    sub g($p is rw) { EVAL(q/$p/) = 3; out $p }; my $z = 1; g($z); out $z;
    is @out.join('~'), '3~3', 'sub g($p is rw) { EVAL(q/$p/) = 3; say $p }; my $z = 1; g($z); say $z';
}

{
    @out = ();
    my @r; for 1..3 -> $i { my $y = $i; @r.push: EVAL q/$y/ }; out @r; @r[0]++; out @r;
    is @out.join('~'), '[1 2 3]~[2 2 3]', 'my @r; for 1..3 -> $i { my $y = $i; @r.push: EVAL q/$y/ }; say @r; @r[0]++; say @r';
}

{
    @out = ();
    my $y = 1; EVAL(q/if 1 { $y }/) = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; EVAL(q/if 1 { $y }/) = 4; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/do { $y }/) = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; EVAL(q/do { $y }/) = 4; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my sub h is rw { $y }; h/) = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; EVAL(q/my sub h is rw { $y }; h/) = 4; say $y';
}

{
    @out = ();
    my %h = a=>1; EVAL(q/%h<a>/) = 4; out %h; EVAL(q/%h/)<b> = 2; out %h;
    is @out.join('~'), '{a => 4}~{a => 4, b => 2}', 'my %h = a=>1; EVAL(q/%h<a>/) = 4; say %h; EVAL(q/%h/)<b> = 2; say %h';
}

{
    @out = ();
    my @a = 1,2; my $i = 1; EVAL(q/@a[$i]/) = 9; out @a; EVAL(q/@a[*-1]/)++; out @a;
    is @out.join('~'), '[1 9]~[1 10]', 'my @a = 1,2; my $i = 1; EVAL(q/@a[$i]/) = 9; say @a; EVAL(q/@a[*-1]/)++; say @a';
}

{
    @out = ();
    my @a = [1,2],3; EVAL(q/@a[0][1]/) = 9; out @a;
    is @out.join('~'), '[[1 9] 3]', 'my @a = [1,2],3; EVAL(q/@a[0][1]/) = 9; say @a';
}

{
    @out = ();
    my $y = 1; use MONKEY-SEE-NO-EVAL; my $s = 'y'; EVAL("\$$s") = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; use MONKEY-SEE-NO-EVAL; my $s = \'y\'; EVAL("\\$$s") = 4; say $y';
}

{
    @out = ();
    my $y = 1; try { EVAL(q/$y/, :lang<Raku>) = 4 }; out $y;
    is @out.join('~'), '4', 'my $y = 1; try { EVAL(q/$y/, :lang<Raku>) = 4 }; say $y';
}

{
    @out = ();
    my $y = 1; my $w = 2; EVAL(q/if 0 { $w } else { $y }/) = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; my $w = 2; EVAL(q/if 0 { $w } else { $y }/) = 4; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y if 1/) = 4; out $y;
    is @out.join('~'), '4', 'my $y = 1; EVAL(q/$y if 1/) = 4; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y += 2/) = 9; out $y;
    is @out.join('~'), '9', 'my $y = 1; EVAL(q/$y += 2/) = 9; say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$y++/); out EVAL(q/$y++/); out $y;
    is @out.join('~'), '2~3', 'my $y = 1; EVAL(q/$y++/); say EVAL(q/$y++/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $q = 4/) = 3; out $y;
    is @out.join('~'), '1', 'my $y = 1; EVAL(q/my $q = 4/) = 3; say $y';
}

{
    @out = ();
    my $y = 1; my $r := EVAL(q/my Int $q = 4/); try { $r = "x" }; out $!.^name; $r = 7; out $r;
    is @out.join('~'), 'X::TypeCheck::Assignment~7', 'my $y = 1; my $r := EVAL(q/my Int $q = 4/); try { $r = "x" }; say $!.^name; $r = 7; say $r';
}

{
    @out = ();
    my $y = 1; EVAL(q/($y = 4)/) = 6; out $y;
    is @out.join('~'), '6', 'my $y = 1; EVAL(q/($y = 4)/) = 6; say $y';
}

{
    @out = ();
    my $y = 1; my @a = EVAL(q/$y = 4/), 3; $y = 5; out @a;
    is @out.join('~'), '[4 3]', 'my $y = 1; my @a = EVAL(q/$y = 4/), 3; $y = 5; say @a';
}

{
    @out = ();
    my $y = 1; my $r = EVAL(q/$y = 4/); $y = 5; out $r;
    is @out.join('~'), '4', 'my $y = 1; my $r = EVAL(q/$y = 4/); $y = 5; say $r';
}

{
    @out = ();
    my $y = 1; my $r = EVAL(q/if 1 { $y }/); $y = 5; out $r;
    is @out.join('~'), '1', 'my $y = 1; my $r = EVAL(q/if 1 { $y }/); $y = 5; say $r';
}

{
    @out = ();
    my $y = 1; my $l = [EVAL(q/$y/)]; $y = 5; out $l; my $h = %(a => EVAL(q/$y/)); $y = 6; out $h;
    is @out.join('~'), '[1]~{a => 5}', 'my $y = 1; my $l = [EVAL(q/$y/)]; $y = 5; say $l; my $h = %(a => EVAL(q/$y/)); $y = 6; say $h';
}

{
    @out = ();
    my $y = 1; sub f { EVAL q/$y/ }; my $r = f(); $y = 5; out $r; my $q := f(); $y = 7; out $q;
    is @out.join('~'), '1~5', 'my $y = 1; sub f { EVAL q/$y/ }; my $r = f(); $y = 5; say $r; my $q := f(); $y = 7; say $q';
}

{
    @out = ();
    my $y = 1; sub f { return EVAL q/$y/ }; my $q := f(); $y = 7; out $q;
    is @out.join('~'), '1', 'my $y = 1; sub f { return EVAL q/$y/ }; my $q := f(); $y = 7; say $q';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $z := $y; $z = 5/); out $y;
    is @out.join('~'), '5', 'my $y = 1; EVAL(q/my $z := $y; $z = 5/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $z := $y; $z++; out $z/); out $y;
    is @out.join('~'), '2~2', 'my $y = 1; EVAL(q/my $z := $y; $z++; say $z/); say $y';
}

{
    @out = ();
    { my $y = 1; EVAL(q/my $z := $y; $z = 5/); out $y };
    is @out.join('~'), '5', '{ my $y = 1; EVAL(q/my $z := $y; $z = 5/); say $y }';
}

{
    @out = ();
    sub g { my $y = 1; EVAL(q/my $z := $y; $z = 5/); out $y }; g;
    is @out.join('~'), '5', 'sub g { my $y = 1; EVAL(q/my $z := $y; $z = 5/); say $y }; g';
}

{
    @out = ();
    my $y = 1; EVAL(q/my $z := $y; $y = 5; out $z/); out $y;
    is @out.join('~'), '5~5', 'my $y = 1; EVAL(q/my $z := $y; $y = 5; say $z/); say $y';
}

{
    @out = ();
    my $y = 1; my $c = { $y }; EVAL(q/my $z := $y; $z = 5/); out $c();
    is @out.join('~'), '5', 'my $y = 1; my $c = { $y }; EVAL(q/my $z := $y; $z = 5/); say $c()';
}

{
    @out = ();
    my $y = 1; EVAL(q/for $y { $_++ }/); out $y;
    is @out.join('~'), '2', 'my $y = 1; EVAL(q/for $y { $_++ }/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/sub f($x is rw) { $x = 4 }; f($y)/); out $y;
    is @out.join('~'), '4', 'my $y = 1; EVAL(q/sub f($x is rw) { $x = 4 }; f($y)/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/$_++ given $y/); out $y;
    is @out.join('~'), '2', 'my $y = 1; EVAL(q/$_++ given $y/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my \z = $y; z = 3/); out $y;
    is @out.join('~'), '3', 'my $y = 1; EVAL(q/my \\z = $y; z = 3/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my @a := ($y, 2); @a[0] = 3/); out $y;
    is @out.join('~'), '3', 'my $y = 1; EVAL(q/my @a := ($y, 2); @a[0] = 3/); say $y';
}

{
    @out = ();
    my $y = 1; EVAL(q/my @a; @a[0] := $y; @a[0] = 3/); out $y;
    is @out.join('~'), '3', 'my $y = 1; EVAL(q/my @a; @a[0] := $y; @a[0] = 3/); say $y';
}

{
    @out = ();
    my $y; EVAL(q/$y<a> = 3/); out $y;
    is @out.join('~'), '{a => 3}', 'my $y; EVAL(q/$y<a> = 3/); say $y';
}

{
    @out = ();
    my $y; EVAL(q/my $z := $y; $z<a> = 3/); out $y;
    is @out.join('~'), '{a => 3}', 'my $y; EVAL(q/my $z := $y; $z<a> = 3/); say $y';
}

{
    @out = ();
    my $y = 1; my $z = 2; sub h($a) { $a }
    EVAL(q/$y/) = EVAL(q/$z/) + h(3); out $y;
    EVAL(h(q/$z/)) = ($y = 7); out $y, $z;
    sub inner { 42 }
    EVAL(q/$y/) = EVAL(q/inner()/); out $y;
    EVAL(q/inner(); $y/) = 3; out $y;
    is @out.join('~'), '5~77~42~3', 'the assigned value may run an EVAL itself';
}

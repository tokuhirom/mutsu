use Test;

# A block of .map, .grep or .first may change the Array it goes over by name:
# $_ shows the change, and the change stays (#26005).

plan 34;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a = <a b>; sub al(\x) { my $y := x; $y = $y ~ '?'; x }; sub st(\x) { x = x ~ '!' }; my @r = @a.map({ my $z = @a.map({ al($_) }).join; st($_) }); out @a;
    is @out.join('~'), '[a?!? b??!]', 'my @a = <a b>; sub al(\\x) { my $y := x; $y = $y ~ \'?\'; x }; sub st(\\x) { x = x ~ \'!\' }; my @r = @a.m';
}

{
    @out = ();
    my @a = <a b>; my @r = @a.map({ my $z = @a.map({ $_ ~= "?" }).join; $_ ~= "!" }); out @a;
    is @out.join('~'), '[a?!? b??!]', 'my @a = <a b>; my @r = @a.map({ my $z = @a.map({ $_ ~= "?" }).join; $_ ~= "!" }); say @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[0] = 9; $_ }); out @r;
    is @out.join('~'), '[9 2]', 'my @a = 1,2; my @r = @a.map({ @a[0] = 9; $_ }); say @r';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ my $q = $_; @a[0]++; $_ }); out @r;
    is @out.join('~'), '[2 2]', 'my @a = 1,2; my @r = @a.map({ my $q = $_; @a[0]++; $_ }); say @r';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ my $q = $_; @a[1]++; $_ }); out @r;
    is @out.join('~'), '[1 4]', 'my @a = 1,2; my @r = @a.map({ my $q = $_; @a[1]++; $_ }); say @r';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map(-> $x { @a[0]++; $x }); out @r;
    is @out.join('~'), '[1 2]', 'my @a = 1,2; my @r = @a.map(-> $x { @a[0]++; $x }); say @r';
}

{
    @out = ();
    my $g='g'; my class C { method al(\x) { x = x ~ "?" } }; my @a=1,2; for @a { $_ := $g; C.al($_) }; out $g, @a;
    is @out.join('~'), 'g??[1 2]', 'my $g=\'g\'; my class C { method al(\\x) { x = x ~ "?" } }; my @a=1,2; for @a { $_ := $g; C.al($_) }; s';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[0] = 9; $_ }); out @r, @a;
    is @out.join('~'), '[9 2][9 2]', 'my @a = 1,2; my @r = @a.map({ @a[0] = 9; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[1] += 3; $_ }); out @r, @a;
    is @out.join('~'), '[1 8][1 8]', 'my @a = 1,2; my @r = @a.map({ @a[1] += 3; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ ++@a[0]; $_ * 2 }); out @r, @a;
    is @out.join('~'), '[4 4][3 2]', 'my @a = 1,2; my @r = @a.map({ ++@a[0]; $_ * 2 }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[1]--; $_ ~= "x"; $_ }); out @r, @a;
    is @out.join('~'), '[1x 0x][1x 0x]', 'my @a = 1,2; my @r = @a.map({ @a[1]--; $_ ~= "x"; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ }); out @r, @a;
    is @out.join('~'), '[1 2][1 2 0]', 'my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my $r = @a.first({ @a[2] = 9; $_ > 5 }); out $r, @a;
    is @out.join('~'), '9[1 2 9]', 'my @a = 1,2,3; my $r = @a.first({ @a[2] = 9; $_ > 5 }); say $r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.map({ @a[$_ - 1] = 0; $_ }); out @r, @a;
    is @out.join('~'), '[0 0 0][0 0 0]', 'my @a = 1,2,3; my @r = @a.map({ @a[$_ - 1] = 0; $_ }); say @r, @a';
}

{
    @out = ();
    my Int @a = 1,2; my @r = @a.map({ @a[0]++; $_ }); out @r, @a;
    is @out.join('~'), '[2 2][3 2]', 'my Int @a = 1,2; my @r = @a.map({ @a[0]++; $_ }); say @r, @a';
}

{
    @out = ();
    my int @a = 1,2; my @r = @a.map({ @a[0]++; $_ }); out @r, @a;
    is @out.join('~'), '[2 2][3 2]', 'my int @a = 1,2; my @r = @a.map({ @a[0]++; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; for 1..2 { @a.map({ @a[1]++; $_ }).eager }; out @a;
    is @out.join('~'), '[1 6]', 'my @a = 1,2; for 1..2 { @a.map({ @a[1]++; $_ }).eager }; say @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[5] = 1; $_ }).head(2); out @r, @a.elems;
    is @out.join('~'), '[1 2]6', 'my @a = 1,2; my @r = @a.map({ @a[5] = 1; $_ }).head(2); say @r, @a.elems';
}

{
    @out = ();
    my @a; my @r = @a.map({ @a[0] = 1; $_ }); out @r, @a;
    is @out.join('~'), '[][]', 'my @a; my @r = @a.map({ @a[0] = 1; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = [1,2],[3,4]; my @r = @a.map({ @a[0] = 7; $_ }); out @r, @a;
    is @out.join('~'), '[7 [3 4]][7 [3 4]]', 'my @a = [1,2],[3,4]; my @r = @a.map({ @a[0] = 7; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a = 5,6; $_ }); out @a;
    is @out.join('~'), '[5 6]', 'my @a = 1,2; my @r = @a.map({ @a = 5,6; $_ }); say @a';
}

{
    @out = ();
    my @a = 1,2; sub f { @a.map({ @a[0]++; $_ }) }; my @r = f; out @r, @a;
    is @out.join('~'), '[2 2][3 2]', 'my @a = 1,2; sub f { @a.map({ @a[0]++; $_ }) }; my @r = f; say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ my @a = 3,4; @a[0]++; $_ }); out @r, @a;
    is @out.join('~'), '[1 2][1 2]', 'my @a = 1,2; my @r = @a.map({ my @a = 3,4; @a[0]++; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = <a b>; my @r = @a.map({ my $z = @a.map({ $_ ~= "?" }).join; $_ ~= "!"; $_ }); out @a, @r;
    is @out.join('~'), '[a?!? b??!][a?! b??!]', 'my @a = <a b>; my @r = @a.map({ my $z = @a.map({ $_ ~= "?" }).join; $_ ~= "!"; $_ }); say @a, @r';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ [+] @a.grep(* > 1) }); out @r, @a;
    is @out.join('~'), '[2 2][1 2]', 'my @a = 1,2; my @r = @a.map({ [+] @a.grep(* > 1) }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2; my @r = @a.map({ @a[0]++; \($_) }); out @a; @r[0][0]++; out @a;
    is @out.join('~'), '[3 2]~[4 2]', 'my @a = 1,2; my @r = @a.map({ @a[0]++; \\($_) }); say @a; @r[0][0]++; say @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ }); out @r, @a;
    is @out.join('~'), '[1 2][1 2 0]', 'my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; True }); out @r, @a;
    is @out.join('~'), '[1 2 0][1 2 0]', 'my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; True }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ > 1 }); out @r, @a;
    is @out.join('~'), '[2][1 2 0]', 'my @a = 1,2,3; my @r = @a.grep({ @a[2] = 0; $_ > 1 }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep({ @a[2]++; $_ }); out @r, @a;
    is @out.join('~'), '[1 2 6][1 2 6]', 'my @a = 1,2,3; my @r = @a.grep({ @a[2]++; $_ }); say @r, @a';
}

{
    @out = ();
    my @a = 1,2,3; my $r = @a.grep({ @a[2] = 0; $_ }); out $r.elems, @a;
    is @out.join('~'), '2[1 2 0]', 'my @a = 1,2,3; my $r = @a.grep({ @a[2] = 0; $_ }); say $r.elems, @a';
}

{
    @out = ();
    my @a = 1,2,3; @a.grep({ @a[2] = 0; $_ }).eager; out @a;
    is @out.join('~'), '[1 2 0]', 'my @a = 1,2,3; @a.grep({ @a[2] = 0; $_ }).eager; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub f { @a[0] = 7 }; my @r = @a.grep({ f(); $_ }); out @a;
    is @out.join('~'), '[7 2 3]', 'my @a = 1,2,3; sub f { @a[0] = 7 }; my @r = @a.grep({ f(); $_ }); say @a';
}

{
    @out = ();
    my @a = 1,2,3; my @r = @a.grep(-> $x { @a[2] = 0; $x }); out @a;
    is @out.join('~'), '[1 2 0]', 'my @a = 1,2,3; my @r = @a.grep(-> $x { @a[2] = 0; $x }); say @a';
}

use Test;

# The `$_` of a `.map` or `.grep` body that made a block reading `$_` before it hands its topic to something that writes it (#26005).

plan 23;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_) }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_) }); say @i, @p';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_ = 4; st($_) }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_ = 4; st($_) }); say @i';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.grep({ $_ }); st($_); 1 }); out @i, @p;
    is @out.join('~'), '[9 9][1 1]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.grep({ $_ }); st($_); 1 }); say @i, @p';
}

{
    @out = ();
    sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.grep({ my @k = <x y>.grep({ $_ }); st($_); 1 }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.grep({ my @k = <x y>.grep({ $_ }); st($_); 1 }); sa';
}

{
    @out = ();
    sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_); $_ }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_); $_ }); say';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $z := $_; $z = 9; $_ }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $z := $_; $z = 9; $_ }); say @i, @p';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $f = -> { $_ = 9 }; $f(); $_ }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $f = -> { $_ = 9 }; $f(); $_ }); say @i, @p';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); \($_) }); @p[0][0] = 9; out @i;
    is @out.join('~'), '[9 2]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); \\($_) }); @p[0][0] = 9; say @i';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_++; a => $_ }); @p[0].value = 9; out @i;
    is @out.join('~'), '[9 3]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_++; a => $_ }); @p[0].value = 9; say @i';
}

{
    @out = ();
    my @i=1,2; my @j=3,4; my @p=@i.map({ my @k = @j.map({ $_++; $_ }); a => $_ }); @p[0].value = 9; out @i, @j;
    is @out.join('~'), '[9 2][5 6]', 'my @i=1,2; my @j=3,4; my @p=@i.map({ my @k = @j.map({ $_++; $_ }); a => $_ }); @p[0].value = 9; say ';
}

{
    @out = ();
    sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.grep({ st($_); 1 }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.grep({ st($_); 1 }); say @i, @p';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.grep({ my @k = <x y>.map({ $_ }); st($_); 1 }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.grep({ my @k = <x y>.map({ $_ }); st($_); 1 }); say @i, @p';
}

{
    @out = ();
    sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_) }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st($x is rw) { $x = 9 }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_) }); say @i,';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.map({ $_ = 4; st($_) }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.map({ $_ = 4; st($_) }); say @i, @p';
}

{
    @out = ();
    sub st(\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my $f = { $_ }; st($_); $f() }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'sub st(\\x) { x = 9 }; my @i=1,2; my @p=@i.map({ my $f = { $_ }; st($_); $f() }); say @i, @p';
}

{
    @out = ();
    sub st(\x) { x = 9; x++; my $y := x; $y++ }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st($_); $_ }); out @i, @p;
    is @out.join('~'), '[11 11][11 11]', 'sub st(\\x) { x = 9; x++; my $y := x; $y++ }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); st';
}

{
    @out = ();
    sub st(\x) { x = 9; x++; my $y := x; $y++ }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_ = 4; st($_); $_ }); out @i, @p;
    is @out.join('~'), '[11 11][11 11]', 'sub st(\\x) { x = 9; x++; my $y := x; $y++ }; my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); $_';
}

{
    @out = ();
    my Int @i=1,2; sub st(\x) { x = "a" }; my @p=@i.map({ my @k = <x y>.map({ $_ }); try st($_); $_ }); out @i, @p;
    is @out.join('~'), '[1 2][1 2]', 'my Int @i=1,2; sub st(\\x) { x = "a" }; my @p=@i.map({ my @k = <x y>.map({ $_ }); try st($_); $_ }); ';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my $f = { $_ = 9 }; $f(); $_ }); out @i, @p;
    is @out.join('~'), '[9 9][9 9]', 'my @i=1,2; my @p=@i.map({ my $f = { $_ = 9 }; $f(); $_ }); say @i, @p';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my $f = { $_++ }; $f(); $_++; $_ }); out @i, @p;
    is @out.join('~'), '[3 4][3 4]', 'my @i=1,2; my @p=@i.map({ my $f = { $_++ }; $f(); $_++; $_ }); say @i, @p';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ 5 }); a => $_ }); @p[1].value=7; out @i;
    is @out.join('~'), '[1 7]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ 5 }); a => $_ }); @p[1].value=7; say @i';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $z := $_; $z = 9; 1 }); out @i;
    is @out.join('~'), '[9 9]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); my $z := $_; $z = 9; 1 }); say @i';
}

{
    @out = ();
    my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); a => $_; }); @p[1].value=7; out @i;
    is @out.join('~'), '[1 7]', 'my @i=1,2; my @p=@i.map({ my @k = <x y>.map({ $_ }); a => $_; }); @p[1].value=7; say @i';
}

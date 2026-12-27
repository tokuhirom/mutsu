use Test;

# How long a `state` variable (also `$` and `once`) of a phaser's own block
# lives: that of an ENTER never starts afresh, that of a loop's NEXT does once
# for each run of the loop, and that of the others each time the phaser runs.

plan 82;

{
    my @r; for 1..3 { ENTER { state $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'for 1..3 { ENTER { state $n = 10; @r.push: $n++ } }';
}

{
    my @r; for 1..3 { NEXT { state $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'for 1..3 { NEXT { state $n = 10; @r.push: $n++ } }';
}

{
    my @r; for 1..2 { for 1..2 { ENTER { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11 12 13',
        'for 1..2 { for 1..2 { ENTER { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; sub f { for 1..2 { ENTER { state $n = 10; @r.push: $n++ } } }; f; f;
    is @r.join(' '), '10 11 12 13',
        'sub f { for 1..2 { ENTER { state $n = 10; @r.push: $n++ } } }; f; f';
}

{
    my @r; for 1..2 { for 1..2 { NEXT { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11 10 11',
        'for 1..2 { for 1..2 { NEXT { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { for 1..2 { LEAVE { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10 10 10',
        'for 1..2 { for 1..2 { LEAVE { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { { LEAVE { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10',
        'for 1..2 { { LEAVE { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { { ENTER { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11',
        'for 1..2 { { ENTER { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; sub f { LEAVE { state $n = 10; @r.push: $n++ }; 1 }; f; f;
    is @r.join(' '), '10 10',
        'sub f { LEAVE { state $n = 10; @r.push: $n++ }; 1 }; f; f';
}

{
    my @r; sub f { ENTER { state $n = 10; @r.push: $n++ }; 1 }; f; f;
    is @r.join(' '), '10 11',
        'sub f { ENTER { state $n = 10; @r.push: $n++ }; 1 }; f; f';
}

{
    my @r; for 1..3 { PRE { state $n = 10; @r.push: $n++; True } };
    is @r.join(' '), '10 10 10',
        'for 1..3 { PRE { state $n = 10; @r.push: $n++; True } }';
}

{
    my @r; for 1..3 { POST { state $n = 10; @r.push: $n++; True } };
    is @r.join(' '), '10 10 10',
        'for 1..3 { POST { state $n = 10; @r.push: $n++; True } }';
}

{
    my @r; sub f { PRE { state $n = 10; @r.push: $n++; True }; 1 }; f; f;
    is @r.join(' '), '10 10',
        'sub f { PRE { state $n = 10; @r.push: $n++; True }; 1 }; f; f';
}

{
    my @r; sub f { POST { state $n = 10; @r.push: $n++; True }; 1 }; f; f;
    is @r.join(' '), '10 10',
        'sub f { POST { state $n = 10; @r.push: $n++; True }; 1 }; f; f';
}

{
    my @r; for 1..3 { ENTER { once @r.push: "o"; @r.push: ++$ } };
    is @r.join(' '), 'o 1 2 3',
        'for 1..3 { ENTER { once @r.push: "o"; @r.push: ++$ } }';
}

{
    my @r; for 1..3 { NEXT { once @r.push: "o"; @r.push: ++$ } };
    is @r.join(' '), 'o 1 2 3',
        'for 1..3 { NEXT { once @r.push: "o"; @r.push: ++$ } }';
}

{
    my @r; for 1..3 { LEAVE { once @r.push: "o"; @r.push: ++$ } };
    is @r.join(' '), 'o 1 o 1 o 1',
        'for 1..3 { LEAVE { once @r.push: "o"; @r.push: ++$ } }';
}

{
    my @r; for 1..3 { NEXT { state $n = 10; @r.push: $n++ }; next if $_ == 2 };
    is @r.join(' '), '10 11 12',
        'for 1..3 { NEXT { state $n = 10; @r.push: $n++ }; next if $_ == 2 }';
}

{
    my @r; for 1..3 { ENTER @r.push: ++$ };
    is @r.join(' '), '1 2 3',
        'for 1..3 { ENTER @r.push: ++$ }';
}

{
    my @r; for 1..3 { NEXT @r.push: ++$ };
    is @r.join(' '), '1 2 3',
        'for 1..3 { NEXT @r.push: ++$ }';
}

{
    my @r; for 1..3 { NEXT @r.push: ++$; next if $_ == 2 };
    is @r.join(' '), '1 2 3',
        'for 1..3 { NEXT @r.push: ++$; next if $_ == 2 }';
}

{
    my @r; for 1..3 { LEAVE @r.push: ++$ };
    is @r.join(' '), '1 2 3',
        'for 1..3 { LEAVE @r.push: ++$ }';
}

{
    my @r; for 1..3 { my $x = ENTER ++$; @r.push: $x };
    is @r.join(' '), '1 2 3',
        'for 1..3 { my $x = ENTER ++$; @r.push: $x }';
}

{
    my @r; for 1..3 { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x };
    is @r.join(' '), '10 11 12',
        'for 1..3 { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x }';
}

{
    my @r; sub f { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x }; f; f;
    is @r.join(' '), '10 11',
        'sub f { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x }; f; f';
}

{
    my @r; my $i = 0; while $i++ < 3 { ENTER { state $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'my $i = 0; while $i++ < 3 { ENTER { state $n = 10; @r.push: $n++ } }';
}

{
    my @r; my $i = 0; while $i++ < 3 { NEXT { state $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'my $i = 0; while $i++ < 3 { NEXT { state $n = 10; @r.push: $n++ } }';
}

{
    my @r; loop (my $i = 0; $i < 3; $i++) { NEXT { state $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'loop (my $i = 0; $i < 3; $i++) { NEXT { state $n = 10; @r.push: $n++ } }';
}

{
    my @r; (1..3).map({ ENTER { state $n = 10; @r.push: $n++ }; 1 }).eager;
    is @r.join(' '), '10 11 12',
        '(1..3).map({ ENTER { state $n = 10; @r.push: $n++ }; 1 }).eager';
}

{
    my @r; (1..3).map({ NEXT { state $n = 10; @r.push: $n++ }; 1 }).eager;
    is @r.join(' '), '10 11 12',
        '(1..3).map({ NEXT { state $n = 10; @r.push: $n++ }; 1 }).eager';
}

{
    my @r; (1..3).map({ LEAVE { state $n = 10; @r.push: $n++ }; 1 }).eager;
    is @r.join(' '), '10 10 10',
        '(1..3).map({ LEAVE { state $n = 10; @r.push: $n++ }; 1 }).eager';
}

{
    my @r; for 1..2 { my &g = { LEAVE { state $n = 10; @r.push: $n++ } }; g; g };
    is @r.join(' '), '10 10 10 10',
        'for 1..2 { my &g = { LEAVE { state $n = 10; @r.push: $n++ } }; g; g }';
}

{
    my @r; for 1..2 { for 1..2 { FIRST { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10',
        'for 1..2 { for 1..2 { FIRST { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { for 1..2 { LAST { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10',
        'for 1..2 { for 1..2 { LAST { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..3 { KEEP { state $n = 10; @r.push: $n++ }; True };
    is @r.join(' '), '10 10 10',
        'for 1..3 { KEEP { state $n = 10; @r.push: $n++ }; True }';
}

{
    my @r; for 1..3 { UNDO { state $n = 10; @r.push: $n++ }; Nil };
    is @r.join(' '), '10 10 10',
        'for 1..3 { UNDO { state $n = 10; @r.push: $n++ }; Nil }';
}

{
    my @r; for 1..3 { ENTER { state @n; @n.push: 1; @r.push: +@n } };
    is @r.join(' '), '1 2 3',
        'for 1..3 { ENTER { state @n; @n.push: 1; @r.push: +@n } }';
}

{
    my @r; for 1..3 { ENTER { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ } };
    is @r.join(' '), '3 5 7',
        'for 1..3 { ENTER { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ } }';
}

{
    my @r; for 1..3 { ENTER { if 1 { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10 10',
        'for 1..3 { ENTER { if 1 { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..3 { ENTER { for 1..2 { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11 10 11 10 11',
        'for 1..3 { ENTER { for 1..2 { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; my class A { method m { ENTER { state $n = 10; @r.push: $n++ }; 1 } }; A.m; A.new.m;
    is @r.join(' '), '10 11',
        'my class A { method m { ENTER { state $n = 10; @r.push: $n++ }; 1 } }; A.m; A.new.m';
}

{
    my @r; my class A { method m { LEAVE { state $n = 10; @r.push: $n++ }; 1 } }; A.m; A.new.m;
    is @r.join(' '), '10 10',
        'my class A { method m { LEAVE { state $n = 10; @r.push: $n++ }; 1 } }; A.m; A.new.m';
}

{
    my @r; if 1 { ENTER { state $n = 10; @r.push: $n++ } }; for 1..2 { if 1 { ENTER { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10 11',
        'if 1 { ENTER { state $n = 10; @r.push: $n++ } }; for 1..2 { if 1 { ENTER { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { if 1 { LEAVE { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 10',
        'for 1..2 { if 1 { LEAVE { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { do { ENTER { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11',
        'for 1..2 { do { ENTER { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { given 1 { ENTER { state $n = 10; @r.push: $n++ } } };
    is @r.join(' '), '10 11',
        'for 1..2 { given 1 { ENTER { state $n = 10; @r.push: $n++ } } }';
}

{
    my @r; for 1..2 { for 1..2 { ENTER { my $v = once { @r.push: "o"; 5 }; @r.push: $v } } };
    is @r.join(' '), 'o 5 5 5 5',
        'for 1..2 { for 1..2 { ENTER { my $v = once { @r.push: "o"; 5 }; @r.push: $v } } }';
}

{
    my @r; for 1..2 { for 1..2 { NEXT { my $v = once { @r.push: "o"; 5 }; @r.push: $v } } };
    is @r.join(' '), 'o 5 5 o 5 5',
        'for 1..2 { for 1..2 { NEXT { my $v = once { @r.push: "o"; 5 }; @r.push: $v } } }';
}

{
    my @r; for 1..2 { for 1..2 { { ENTER { state $n = 10; @r.push: $n++ } } } };
    is @r.join(' '), '10 11 12 13',
        'for 1..2 { for 1..2 { { ENTER { state $n = 10; @r.push: $n++ } } } }';
}

{
    my @r; for 1..2 { for 1..2 { ENTER { state $n = 10; @r.push: $n++ }; ENTER { state $n = 20; @r.push: $n++ } } };
    is @r.join(' '), '10 20 11 21 12 22 13 23',
        'for 1..2 { for 1..2 { ENTER { state $n = 10; @r.push: $n++ }; ENTER { state $n = 20; @r.push: $n++ } } }';
}

{
    my @r; for 1..3 { NEXT { state $n = 10; @r.push: $n++ }; NEXT { state $n = 20; @r.push: $n++ }; next if $_ == 2 };
    is @r.join(' '), '20 10 21 11 22 12',
        'for 1..3 { NEXT { state $n = 10; @r.push: $n++ }; NEXT { state $n = 20; @r.push: $n++ }; next if $_ == 2 }';
}

{
    my @r; for 1..3 { ENTER { state $n = 10 if True; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'for 1..3 { ENTER { state $n = 10 if True; @r.push: $n++ } }';
}

{
    my @r; for 1..3 { ENTER { state Int $n = 10; @r.push: $n++ } };
    is @r.join(' '), '10 11 12',
        'for 1..3 { ENTER { state Int $n = 10; @r.push: $n++ } }';
}

{
    my @r; for 1..3 { ENTER { state %h; %h{$_}++; @r.push: %h.elems } };
    is @r.join(' '), '1 2 3',
        'for 1..3 { ENTER { state %h; %h{$_}++; @r.push: %h.elems } }';
}

{
    my @r; for 1..3 { ENTER { @r.push: (state $n = 10)++ } };
    is @r.join(' '), '10 11 12',
        'for 1..3 { ENTER { @r.push: (state $n = 10)++ } }';
}

{
    my @r; multi sub f($a, $b = 2) { ENTER { state $n = 10; @r.push: $n++ }; 1 }; f 1; f 1, 2;
    is @r.join(' '), '10 11',
        'multi sub f($a, $b = 2) { ENTER { state $n = 10; @r.push: $n++ }; 1 }; f 1; f 1, 2';
}

{
    my @r; for 1..2 { for 1..2 { ENTER @r.push: ++$ } };
    is @r.join(' '), '1 2 1 2',
        'for 1..2 { for 1..2 { ENTER @r.push: ++$ } }';
}

{
    my @r; sub f { ENTER @r.push: ++$; 1 }; f; f;
    is @r.join(' '), '1 2',
        'sub f { ENTER @r.push: ++$; 1 }; f; f';
}

{
    my @r; for 1..3 { PRE { ++$ < 9 }; ENTER { @r.push: ++$ }; @r.push: ++$ };
    is @r.join(' '), '1 1 2 2 3 3',
        'for 1..3 { PRE { ++$ < 9 }; ENTER { @r.push: ++$ }; @r.push: ++$ }';
}

{
    my @r; { LEAVE { state $n = 1; @r.push: $n++; for 1..2 { state $m = 5; @r.push: $m++ } } } for 1..2;
    is @r.join(' '), '1 5 6 1 5 6',
        '{ LEAVE { state $n = 1; @r.push: $n++; for 1..2 { state $m = 5; @r.push: $m++ } } } for 1..2';
}

{
    my @r; for 1..3 { ENTER { state $n = 10; my &c = { $n++ }; c; @r.push: $n } };
    is @r.join(' '), '11 12 13',
        'for 1..3 { ENTER { state $n = 10; my &c = { $n++ }; c; @r.push: $n } }';
}

{
    my @r; for 1..3 { ENTER { state ($a, $b); $a++; $b += 2; @r.push: $a + $b } };
    is @r.join(' '), '3 6 9',
        'for 1..3 { ENTER { state ($a, $b); $a++; $b += 2; @r.push: $a + $b } }';
}

{
    my @r; for 1..3 { NEXT { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ }; next if $_ == 2 };
    is @r.join(' '), '3 5 7',
        'for 1..3 { NEXT { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ }; next if $_ == 2 }';
}

{
    my @r; for 1..2 { { LEAVE { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ } } };
    is @r.join(' '), '3 3',
        'for 1..2 { { LEAVE { state ($a, $b) = 1, 2; @r.push: $a++ + $b++ } } }';
}

{
    my $n = 1; my @r; for 1..3 { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n };
    is @r.join(' '), '10 1 11 1 12 1',
        'my $n = 1; for 1..3 { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n }';
}

{
    my @r; for 1..3 { my $x = ENTER { state @n; @n.push: 1; +@n }; @r.push: $x };
    is @r.join(' '), '1 2 3',
        'for 1..3 { my $x = ENTER { state @n; @n.push: 1; +@n }; @r.push: $x }';
}

{
    my @r; for 1..3 { ENTER { state $n = 10; $n++; CATCH { default { } }; @r.push: $n; die } };
    is @r.join(' '), '11 12 13',
        'for 1..3 { ENTER { state $n = 10; $n++; CATCH { default { } }; @r.push: $n; die } }';
}

{
    my $n = 1; my @r; for 1..3 { ENTER { state $n = 10; $n++; @r.push: $n }; @r.push: $n };
    is @r.join(' '), '11 1 12 1 13 1',
        'my $n = 1; for 1..3 { ENTER { state $n = 10; $n++; @r.push: $n }; @r.push: $n }';
}

{
    my $n = 1; my @r; for 1..3 { NEXT { state $n = 10; $n++; @r.push: $n }; @r.push: $n; next if $_ == 2 };
    is @r.join(' '), '1 11 1 12 1 13',
        'my $n = 1; for 1..3 { NEXT { state $n = 10; $n++; @r.push: $n }; @r.push: $n; next if $_ == 2 }';
}

{
    my $n = 1; my @r; for 1..3 { LEAVE { state $n = 10; $n++; @r.push: $n }; @r.push: $n; next if $_ == 2 };
    is @r.join(' '), '1 11 1 11 1 11',
        'my $n = 1; for 1..3 { LEAVE { state $n = 10; $n++; @r.push: $n }; @r.push: $n; next if $_ == 2 }';
}

{
    my $n = 1; my @r; sub f { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n }; f; f; f;
    is @r.join(' '), '10 1 11 1 12 1',
        'my $n = 1; sub f { my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n }; f; f; f';
}

{
    my @r; for 1..3 { my $n = 7; my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n };
    is @r.join(' '), '10 7 11 7 12 7',
        'for 1..3 { my $n = 7; my $x = ENTER { state $n = 10; $n++ }; @r.push: $x, $n }';
}

{
    my $n = 1; my @r; sub f { ENTER { my $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { ENTER { my $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my $n = 1; my @r; sub f { my $x = ENTER { my $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { my $x = ENTER { my $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my $n = 1; my @r; sub f { ENTER { state $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { ENTER { state $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my $n = 1; my @r; sub f { LEAVE { state $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { LEAVE { state $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my $n = 1; my @r; sub f { { state $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { { state $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my $n = 1; my @r; sub f { my $x = do { state $n = 10; $n++ }; @r.push: $n }; f; f;
    is @r.join(' '), '1 1',
        'my $n = 1; sub f { my $x = do { state $n = 10; $n++ }; @r.push: $n }; f; f';
}

{
    my @r; for 1..3 { ENTER { state $n = 10; $n++; @r.push: $n }; my $n = 7;  @r.push: $n };
    is @r.join(' '), '11 7 12 7 13 7',
        'for 1..3 { ENTER { state $n = 10; $n++; @r.push: $n }; my $n = 7;  @r.push: $n }';
}

{
    my @r; for 1..3 { my $n = 7;  @r.push: $n; NEXT { state $n = 10; $n++; @r.push: $n } };
    is @r.join(' '), '7 11 7 12 7 13',
        'for 1..3 { my $n = 7;  @r.push: $n; NEXT { state $n = 10; $n++; @r.push: $n } }';
}

{
    my @r; for 1..3 { my $n = 7; ENTER { state $n = 10; $n++; @r.push: $n };  @r.push: $n; NEXT { @r.push: $n } };
    is @r.join(' '), '11 7 7 12 7 7 13 7 7',
        'for 1..3 { my $n = 7; ENTER { state $n = 10; $n++; @r.push: $n };  @r.push: $n; NEXT { @r.push: $n } }';
}

{
    my @r; sub f { ENTER { state $n = 10; $n++; @r.push: $n }; my $n = 7; @r.push: $n }; f; f; f;
    is @r.join(' '), '11 7 12 7 13 7',
        'sub f { ENTER { state $n = 10; $n++; @r.push: $n }; my $n = 7; @r.push: $n }; f; f; f';
}

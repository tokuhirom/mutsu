use Test;

# An `if` branch that declares a `my` runs under a branch scope that restores
# shadowed names on exit. Outer variables the branch only reads or writes are
# not reconciled by name there (#17874); these pin that they keep their values.

plan 8;

{
    my $x = 1;
    my $y = 0;
    for ^3 { if True { my $z = 5; $y += $z; $x = $x + 1 } }
    is $x, 4, 'outer scalar written inside the branch keeps the write';
    is $y, 15, 'outer accumulator updated inside the branch';
}

{
    my $x = 99;
    for ^2 { $x = $x + 1; if True { my $x = 5; $x++ } }
    is $x, 101, 'a shadowing my in the branch leaves the outer variable alone';
}

{
    my $a = 1;
    my @s;
    for ^2 { $a++; if True { my $b = $a; @s.push: { $a + $b } } }
    is @s.map({ $_() }).join(','), '5,6', 'closures in the branch see the outer variable live';
}

{
    my $q = 1;
    $q = 7;
    if True { my $r = 1; is EVAL('$q + $r'), 8, 'EVAL in the branch reads the outer variable' }
}

{
    my @ch = <a b c>;
    my $n = 0;
    loop (my Int $i = 0; $i < @ch.elems; $i = $i + 1) {
        my Str $chunk := @ch[$i];
        if $chunk ne 'b' { my $u = $chunk.uc; $n += $u.ord }
        $n++;
    }
    is $n, 65 + 67 + 3, 'a bound loop local read inside a declaring branch';
}

{
    my $t = 0;
    sub bump() { $t++ }
    for ^3 { if True { my $w = 1; bump(); $t += $w } }
    is $t, 6, 'an outer variable a routine also writes';
}

{
    my $s = 'x';
    for ^2 { if True { my $k = 'y'; $s ~= $k } else { my $k = 'z'; $s ~= $k } }
    is $s, 'xyy', 'concat-assign to an outer variable inside a declaring branch';
}

use Test;

# A loop that has run often enough goes to native code. A condition there must
# have the same truth as before: a Rat is false when its numerator is 0, and a
# string that the loop appends to is false when it is empty.

plan 12;

{
    my &c = -> $x { my $w = 0; while $x { $w = 1; last }; $w };
    is (^300).map({ c(0.0) }).sum, 0, 'while 0.0 never runs';
    is (^300).map({ c(0.5) }).sum, 300, 'while 0.5 always does';
    is (c(0/1), c(0e0), c(1e0), c(""), c("0"), c(FatRat.new(0, 1))).join(' '), '0 0 1 0 1 0', 'other values after that';
}

{
    my $turns = 0;
    for ^200 { my $x = 5.0; while $x { $x -= 0.5; last if ++$turns > 9000 } }
    is $turns, 2000, 'a Rat counted down to 0 ends its loop';
}

{
    my $turns = 0;
    for ^200 { my $x = 5.0; until !$x { $x -= 0.5; last if ++$turns > 9000 } }
    is $turns, 2000, 'also as until !$x';
}

{
    my $x = 0.0; my $n = 0;
    for ^300 { $x += 0.0; $n++ if $x }
    is $n, 0, 'if with a Rat of 0';
}

{
    my $before = 1; my $s = ""; my $n = 0;
    for ^300 { $s ~= ""; if $s { $n++ } }
    is $n, 0, 'if with a string that stays empty';
}

{
    my $s = "0"; my $n = 0;
    for ^300 { $s ~= ""; if $s { $n++ } }
    is $n, 300, 'if with the string "0"';
}

{
    my $s = ""; my $n = 0;
    for ^300 { $s ~= "a"; $n++ if $s }
    is $n, 300, 'if with a string that grows';
}

{
    my $before = 1; my $s = ""; my $n = 0;
    for ^300 { $s ~= ""; unless $s { $n++ } }
    is $n, 300, 'unless with an empty string';
}

{
    my $n = 0;
    for ^3 { my $s = ""; my $i = 0; while $i < 300 { $s ~= ""; $i++; $n++ if $s } }
    is $n, 0, 'in a loop inside a loop';
}

{
    my $s = ""; my $n = 0;
    until $s { $n++; $s ~= "x" if $n > 200; last if $n > 400 }
    is $n, 201, 'until the string has something';
}

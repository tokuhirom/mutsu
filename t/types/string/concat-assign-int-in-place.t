use Test;

# `$s ~= $int` appends the Int's decimal text to the slot's buffer in place
# (#19751), alongside `Str` operands. These pin the results, the sharing
# semantics and the shapes that must still take the general path.

plan 9;

{
    my $s = '';
    my $sep = ',';
    for ^200 -> $i {
        $s ~= $i;
        $s ~= $sep;
        $s ~= "<$i>";
    }
    is $s, (^200).map({ "$_,<$_>" }).join, 'Int, Str variable and interpolated appends interleave';
}

{
    my $s = 'n';
    $s ~= -42;
    $s ~= 0;
    $s ~= 9223372036854775807;
    $s ~= -9223372036854775808;
    is $s, 'n-4209223372036854775807-9223372036854775808', 'negative, zero and i64-edge Ints';
}

{
    my $s = 'x';
    $s ~= 2 ** 70;
    is $s, 'x1180591620717411303424', 'a big Int still stringifies (general path)';
}

{
    my $s = 'abc';
    my $b = $s;
    $s ~= 1;
    $s ~= 23;
    is $b, 'abc', 'a string shared before the append keeps its old text';
    is $s, 'abc123', 'the appending side sees every Int';
}

{
    my $s = "e";
    $s ~= 5;
    $s ~= "\x[301]";
    is $s.chars, 2, 'a combining mark after an Int composes onto the last digit';
}

{
    my $s;
    $s ~= 7;
    is $s, '7', 'an undefined LHS is seeded with the empty string';
}

{
    my Str $s = 'v';
    $s ~= 1;
    is $s, 'v1', 'a Str-typed slot takes an Int operand';
}

{
    my $s = 'u';
    {
        sub infix:<~>($a, Int $b) { ($a, '<', $b, '>').join }
        $s ~= 3;
    }
    is $s, 'u<3>', 'a user infix:<~> still sees the Int operand';
}

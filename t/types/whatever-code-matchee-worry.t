use Test;

# `*.abs ~~ Int` matches the code itself: rakudo worries about it.

sub errors($code) {
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err);
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

plan 6;

my $text = "WhateverCode on LHS of smart-match does not curry the smart-match expression.";
is errors('my $x = *.abs ~~ Int'), qq:to/END/, 'the worry and its place';
    Potential difficulties:
        $text
        Try placing the WhateverCode expression on the RHS instead if results are not as expected.
        at -e:1
        ------> my \$x = <HERE>*.abs ~~ Int
    END
is errors('my $x = (1,2).first(* + 1 ~~ 2)').comb($text).elems, 1, 'in an argument, once';
for 'my $x = * ~~ Int', 'my $x = *.abs !~~ Int', 'my $x = (*.abs) ~~ Code',
    'no worries; my $x = *.abs ~~ Int' -> $code {
    is errors($code), '', "none: $code";
}

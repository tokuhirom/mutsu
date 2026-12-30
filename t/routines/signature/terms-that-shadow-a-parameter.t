use Test;

# `my \e = 7` in a nested scope says nothing about the `\e` it shadows.

plan 19;

# Each body shadows the parameter `e` and leaves it writable.
sub writes(&body) { my $x = 1; body($x); $x }
is writes(-> \e { { my \e = 7; }; e = 9 }), 9, 'a block';
is writes(-> \e { if 1 { my \e = 7; }; e = 9 }), 9, 'a branch';
is writes(-> \e { given 5 -> \e { e }; e = 9 }), 9, 'given -> \e';
is writes(-> \e { with 5 -> \e { e }; e = 9 }), 9, 'with -> \e';
is writes(-> \e { for 1..2 { my \e = 7; }; e = 9 }), 9, 'for';
is writes(-> \e { for 1..2 { my \e = 7; next }; e = 9 }), 9, 'for, left by next';
is writes(-> \e { my $n = 0; while $n++ < 2 { my \e = 7; }; e = 9 }), 9, 'while';
is writes(-> \e { loop { my \e = 7; last }; e = 9 }), 9, 'loop, left by last';
is writes(-> \e { my $n = 0; repeat { my \e = 7; } while $n++ < 2; e = 9 }), 9, 'repeat';
is writes(-> \e { try { my \e = 7; 1 }; e = 9 }), 9, 'try';
is writes(-> \e { try { my \e = 7; die }; e = 9 }), 9, 'try, left by die';
is writes(-> \e { { my \e = 7; die; CATCH { default { } } }; e = 9 }), 9, 'a block with CATCH';
is writes(-> \e { my $y = do { my \e = 7; e }; e = 9 }), 9, 'do';
is writes(-> \e { quietly { my \e = 7; warn 1 }; e = 9 }), 9, 'quietly';
is writes(-> \e { for 1..2 { for 1..2 { my \e = 7; } }; e = 9 }), 9, 'nested loops';

# A read-only term stays read-only behind a shadowing one.
{
    my \e = 5;
    for 1 { my \e = 7; }
    try { my \e = 7; }
    is e, 5, 'the enclosing term keeps its value';
    dies-ok { e = 3 }, '... and is not writable';
    is e, 5, '... after the refused store';
}
sub refuses(\e) { for 1 { my \e = 7; }; e = 9 }
dies-ok { refuses(1) }, 'a parameter given a value is not writable';

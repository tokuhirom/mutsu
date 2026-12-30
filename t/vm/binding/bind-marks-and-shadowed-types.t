use Test;

plan 6;

{
    my ($x, $a, $b) = 1, 5, 3;
    try {
        $x := die 'u';
        CATCH { default { $b = $a } }
    }
    $a = 7;
    $b = 1;
    is $a, 7, 'an assignment in a CATCH behind a failed bind copies';
}

{
    my Int $n := 3;
    { my Str $n := 'a' }
    try { $n := 'y' }
    isa-ok $!, X::TypeCheck::Binding, 'an inner variable of the name leaves the type alone';
    is $n, 3, '... and the variable';
}

{
    my Int $n := 3;
    my $refused;
    {
        my Str $n := 'a';
        try { $n := 5 }
        $refused = $!;
    }
    isa-ok $refused, X::TypeCheck::Binding, 'the inner variable has its own type';
    try { $n := 4 }
    nok $!.defined, 'the outer one takes its type';
    is $n, 4, '... and holds the value';
}

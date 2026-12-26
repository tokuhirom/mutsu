use Test;

# `no fatal` in a `try` block keeps the Failures of its calls as values. It had
# no effect there (#24636).

plan 11;

sub refuse { fail "x" }

{
    my $seen;
    try { no fatal; my $f = refuse; $seen = $f.^name }
    is $seen, 'Failure', 'the result of a call is a Failure';
    is-deeply $!, Nil, '... and there is no error';
}

{
    my $value = try { no fatal; refuse };
    is $value.^name, 'Failure', 'the Failure is the value of the block';
    is-deeply $!, Nil, '... and there is no error';
    $value.so;
}

{
    my $value = try { no fatal; +"a" };
    is $value.^name, 'Failure', 'the same for an operator';
    $value.so;
}

{
    my $after = False;
    try { my $f = refuse; no fatal; $after = True; $f.so }
    ok $after, 'the pragma covers the statements before it';
}

{
    my $after = False;
    try { no fatal; my $f = refuse; $f + 1; $after = True }
    nok $after, 'a use of the Failure throws';
    is $!.message, 'x', '... its exception';
}

{
    my $after = False;
    try { my $f = refuse; $after = True }
    nok $after, 'without the pragma the call throws';
    is $!.message, 'x', '... its exception';
}

{
    my $after = False;
    try { no fatal; use fatal; my $f = refuse; $after = True }
    nok $after, 'the last pragma decides';
}

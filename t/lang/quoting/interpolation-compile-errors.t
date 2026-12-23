use Test;

# rakudo 2026.11 is the reference (#23143).

plan 16;

sub refuses($code, $type, $message, $desc) {
    try EVAL $code;
    my $error = $!;
    ok $error.defined && $error.^name.starts-with($type) && $error.message.contains($message), $desc
        or diag $error.defined ?? "{$error.^name}: {$error.message}" !! 'no error';
}

# --- a quoted method name needs its parentheses
{
    my $needs = 'Quoted method name requires parenthesized arguments';
    for "my \$s = 'abc'; \$s.'uc'", "my \$s = 'abc'; \"\$s.'uc'\"", "my \$s = 'abc'; \"\$s.'uc'[0]\"",
        "my \$s = 'abc'; \"\$s.'uc x'\"", "my \$s = 'abc'; \$s .= 'uc'", "my \$s = 'abc'; \$s>>.'uc'",
        "\$_ = 'abc'; .'uc'", "my \$s = 'abc'; qq\{\$s.\"uc\"}" -> $code {
        refuses $code, 'X::Comp::AdHoc', $needs, $code;
    }
    my $s = 'abc';
    is "$s.'uc'()", 'ABC', 'with them it is called';
    is qq{$s."uc x" y}, 'abc."uc x" y', 'a double quote before a space is text';
}

# --- two terms in an interpolated subscript
{
    for 'my @a = 1, 2; "@a[1 2]"', 'my @a = 1, 2; "@a[0, 1 2]"', 'my %a = a => 1; "%a{1 2}"', '"$(1 2)"' -> $code {
        refuses $code, 'X::Syntax::Confused', 'Two terms in a row', $code;
    }
    my @a = 1, 2;
    is "@a[1 .pred]", '1', 'one term with a space in it';
    is "@a[0..*]", '1 2', 'a range';
}

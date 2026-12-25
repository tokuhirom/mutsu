use Test;

# An error inside a control statement read as a term is reported as it is,
# not as a failure to read the term.

plan 6;

for 'my $x = do given 5 { when 3 {"a"} when 4 {"b"} }',
    'my $x = do given 5 { when 3 {"a"} default {"b"} }',
    'my $x = do for 1 { if 1 {2} 3 }',
    'my $x = (given 5 { when 3 {"a"} default {"b"} })',
    'my $x = (with 5 { if 1 {2} 3 })' -> $code {
    try EVAL $code;
    ok ($! // '').gist.contains('Strange text after block'), $code;
}

sub given($x) { "called $x" }
is given(3), 'called 3', 'a routine named like a control statement';

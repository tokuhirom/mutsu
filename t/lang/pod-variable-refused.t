use Test;

# A RakuDoc variable Rakudo does not have is refused where a statement starts
# and in a declaration too, not read as an anonymous `@` and an assignment.

plan 7;

for '$=foo', '@=data', '%=data', '&=data', 'my @=foo', 'my $=foo' -> $code {
    my $variable = $code.words.tail;
    throws-like { EVAL $code }, Exception,
        message => /"RakuDoc variable $variable NYI"/, $code;
}
lives-ok { EVAL '@=(1, 2); %=(a => 1); my $x = 7; $x %=4; 1' },
    'an anonymous variable is still assigned';

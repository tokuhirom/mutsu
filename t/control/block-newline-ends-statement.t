use Test;

plan 5;

# A block-final `}` at the end of a line ends the statement, so the next
# line's `!.defined` is a new statement, not a negated `.` metaoperator.
{
    $_ = Any;
    my $f = sub { 1 }
    !.defined || flunk 'not reached';
    ok $f ~~ Sub, 'anon sub followed by a !.method line';
}

{
    $_ = Any;
    my $r = regex { a }
    !.defined || flunk 'not reached';
    ok 'a' ~~ $r, 'anon regex followed by a !.method line';
}

{
    my $t = token { b }
    my $seen = 0;
    !$seen.defined || $seen++;
    is $seen, 1, 'anon token followed by a !$var line';
}

# The shape from Email::Address: a regex built in a `where` block,
# followed by a `!.defined || ...` line.
subset Balanced of Str where {
    my $parens;
    $parens = regex { [ <-[()]> | '(' ~ ')' $parens ]* }
    !.defined || ?/^ $parens $/
};
ok 'a(b)c' ~~ Balanced, 'balanced string matches the subset';
nok 'a(b' ~~ Balanced, 'unbalanced string does not';

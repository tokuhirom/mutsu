use Test;

# What a refused regex says and where it points: the message, and the excerpt
# in front of the marker.

# Cost: one EVAL.
sub report(Str $code, Str $message, Str $pre) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    # Several complaints: the place of the first.
    my $first = $error ~~ X::Comp::Group ?? ($error.sorrows[0] // $error.panic) !! $error;
    subtest $code, {
        plan 2;
        is ($error.?message // '').words.join(' ').substr(0, $message.chars), $message, 'message';
        is ($first.?pre // '').subst('<BOL>', ''), $pre, 'place';
    }
}

my $assertion = "Unable to parse expression in metachar:sym<assert>; couldn't find final '>'";
report '/<alpha+digit>/', $assertion, '/<alpha';
report 'm/x <.a+b>/', $assertion, 'm/x <.a';
report 'my token t { <alpha-[a]> }', $assertion, 'my token t { <alpha';

my $dash = 'Unsupported use of - as character range.';
report '/<[a-z]>/', $dash, '/<[a-';
report '/x<-[\w -z]>/', $dash, '/x<-[\w -';
report '/<[-a]> <[a-]> <[a..c-z]>/', $dash, '/<[-a]> <[a-]> <[a..c-';

report '/ab{2,3}c/', 'Unsupported use of {N,M} as general quantifier.', '/ab{2,3}';
report '/a\K b/', 'Unsupported use of \K. In Raku please use: <( for discarding text', '/a\K';
report '/\Aa/', 'Unsupported use of \A', '/\A';
report '/a\z/', 'Unsupported use of \z', '/a\z';
report 's/a\b/x/', 'Unsupported use of \b.', 's/a\b';
report '/(a\B)/', 'Unsupported use of \B.', '/(a\B';

my $separator = 'Missing quantifier on the left argument of %';
report '/a % b/', $separator, '/a %';
report '/(a %% b)/', $separator ~ '%', '/(a %%';
report '/a+ % b % c/', $separator, '/a+ % b %';
report '/[a+ %] b/', $separator, '/[a+ %';
report '/a+ % , /', $separator, '/a+ %';

report '/a b **3..1/', 'Cannot use empty Range as quantifier', '/a b ';
report '/(?:a)/', 'Quantifier quantifies nothing', '/(?:';
report '/(?<n>a)/', 'Quantifier quantifies nothing', '/(?';
report '/(?<=a)b/', 'Quantifier quantifies nothing', '/(?';
report '/??a/', 'Quantifier quantifies nothing', '/??';
report '/a\c[NOSUCH]/', "Unrecognized character name 'NOSUCH'", '/a\c[NOSUCH';
report '/a\C b/', 'Unrecognized \c character', '/a\C';
report '/\o9/', "'9' is not a valid number", '/\o9';

report '/ /', 'Null regex not allowed.', '/ /';
report 'my token t { }', 'Null regex not allowed.', 'my token t { ';
report '/~a/', 'Null regex not allowed.', '/';
report '/a|~b/', 'Null regex not allowed.', '/a|';
report '/<~~0>/', 'Sorry, ~~ regex assertion with a capture is not yet implemented', '/<~~0';
report '/<~~foo>/', 'Sorry, ~~ regex assertion with a capture is not yet implemented', '/<~~foo';

my $tilde = 'Unrecognized regex metacharacter ~ (must be quoted to match literally)';
report '/a ~ b/', $tilde, '/';
report '/(a ~)/', $tilde, '/(';
report '/<~a>/', 'Unrecognized regex metacharacter < (must be quoted to match literally) ' ~ $tilde, '/';
report 'my token t { a , b }',
    'Unrecognized regex metacharacter , (must be quoted to match literally) Malformed token',
    'my token t { ';

# A declaration without its closing brace
report 'token t { a', 'Regex not terminated. Malformed token', 'token t { a';
report 'say regex { a', 'Regex not terminated. Malformed regex', 'say regex { a';
report 'my rule r { a ( b',
    "Regex not terminated. Unable to parse expression in metachar:sym<( )>; couldn't find final ')'",
    'my rule r { a ( b';

# What stays valid
is ~('(a)' ~~ /'(' ~ ')' a/), '(a)', 'a goal';
is ~('a,a' ~~ /a+ % ','/), 'a,a', 'a separator';
is ~('((a))' ~~ /'(' [a | <~~>] ')'/), '((a))', '<~~>';
is ~('a-b' ~~ /<[a..b -]>+/), 'a-b', 'a `-` at the end of a class';

done-testing;

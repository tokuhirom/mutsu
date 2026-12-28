use Test;

# What rakudo says of a Perl 5 variable and of a dereference block, and what
# is no such variable but an anonymous `$`, `@` or `%` with an operator behind.

plan 63;

sub refused($code, $message, $behind?) {
    my $error;
    {
        CATCH { default { $error = $_ } }
        use MONKEY-SEE-NO-EVAL;
        EVAL $code;
    }
    ok $error.defined && $error.message.contains($message), "$code: $message"
        or diag($error.defined ?? $error.message !! 'no error');
    with $behind {
        is $error.?pre, $_, "$code: the place";
    }
}

# The variables.
refused 'my $r = $@; 1',        'Unsupported use of $@ variable; in Raku please use $!';
refused 'if $@ { }',            'Unsupported use of $@ variable; in Raku please use $!';
refused 'my @- = 1',            'Unsupported use of @- variable; in Raku please use .from method', 'my @-';
refused 'my %+ = 1',            'Unsupported use of %+ variable; in Raku please use .to method', 'my %+';
refused 'say (@-)',             'Unsupported use of @- variable', 'say (@-';
refused 'say [@+, 1]',          'Unsupported use of @+ variable', 'say [@+';
refused 'say $-[1]',            'Unsupported use of @- variable', 'say $-[';
refused 'say $+[1]',            'Unsupported use of @+ variable', 'say $+[';
refused 'say @-[1]',            'Unsupported use of @- variable', 'say @-[';
refused 'say %!;',              'Unsupported use of %! variable', 'say %!';
refused 'say $.;',              'Unsupported use of $. variable; in Raku please use the .kv method', 'say $.';
refused 'say $. + 1',           'Unsupported use of $. variable', 'say $.';
refused 'say $\\; 1',           'Unsupported use of $\\ variable', 'say $\\';
refused 'say ($, => 1)',        'Unsupported use of $, variable', 'say ($,';
refused '$/ = "a"',             'Unsupported use of $/ variable; in Raku please use the filehandle\'s .nl-in attribute', '$/';
refused 'sub f { $^O }',        'Unsupported use of $^O variable; in Raku please use VM.osname';
refused 'sub f { $^X; 1 }',     'Unsupported use of $^X variable; in Raku please use $*EXECUTABLE-NAME';

# An operator without its operand.
refused 'say $|; 1',            'Missing required term after infix', 'say $|';
refused 'say $+; 1',            'Missing required term after infix', 'say $+';
refused 'say $~; 1',            'Missing required term after infix', 'say $~';
refused 'say $^; 1',            'Missing required term after infix', 'say $^';
refused 'say @~;',              'Missing required term after infix', 'say @~';

# Regexes.
refused '"a" ~~ /a @{b}/',          'Unsupported use of @{b}. In Raku please use: @b.', '"a" ~~ /a @{b}';
refused '"a" ~~ m{a @{b}}',         'Unsupported use of @{b}. In Raku please use: @b.', '"a" ~~ m{a @{b}';
refused 'my regex r { a @{b} c }',  'Unsupported use of @{b}. In Raku please use: @b.', 'my regex r { a @{b}';
refused 'my token t { a $#x c }',   'Unsupported use of $#x variable; in Raku please use @x.end', 'my token t { a $#x';
refused '"a" ~~ /$#x/',             'Unsupported use of $#x variable; in Raku please use @x.end', '"a" ~~ /$#x';
refused '"a" ~~ /@{[1]}/',          'Unrecognized regex metacharacter @';

# Strings and words.
refused 'say "@{b"',            'Two terms in a row', 'say "@{b';
refused 'say <<a @{b} c>>',     'Unsupported use of @{b}. In Raku please use: {@b}.', 'say <<a @{b}';
refused 'say <<a ${b} c>>',     'Unsupported use of ${b}. In Raku please use: {$b}.', 'say <<a ${b}';

# Raku's own.
{
    is ($~~1), False, 'an anonymous $ and a smartmatch';
    is-deeply [$@][0], [], 'an anonymous array in item context';
    is ($/ = 5), 5, '$/ takes a value that is no string';
    is (5 %+ 3), 2, 'an infix % with a prefix behind it';
    ok "abc" ~~ /c$/, 'the end of a string';
    is "ab" ~~ / a ${ 1; } /, Nil, 'the end of a string and a code block';
}

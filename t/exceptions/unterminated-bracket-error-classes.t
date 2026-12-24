use Test;

# What an unclosed bracket or quote is reported as, and where it starts.

my @goals =
    'f(1, 2',               'argument list',            ')', 1,
    '(1, 2',                'parenthesized expression', ')', 1,
    '[1, 2',                'array composer',           ']', 1,
    'my @a; @a[1',          'subscript',                ']', 1,
    'my %h; %h{1',          'subscript',                '}', 1,
    'say $(1',              'contextualizer',           ')', 1,
    'say @(1',              'contextualizer',           ')', 1,
    'say %(a => 1',         'contextualizer',           ')', 1,
    '<a b',                 'quote words',              '>', 1,
    '«a b',                 'shell-quote words',        '»', 1,
    ':a(1',                 'parenthesized expression', ')', 1,
    ':a[1',                 'array composer',           ']', 1,
    ':a<b',                 'quote words',              '>', 1,
    # the innermost bracket, and its line
    'say [1, (2, 3',        'parenthesized expression', ')', 1,
    "say 1;\nsay (1,\n2;\nsay 3", 'parenthesized expression', ')', 2,
    # an operator has its operand
    'say 1 + (2 * 3',       'parenthesized expression', ')', 1,
    # another bracket's closer
    'say (1, 2]',           'parenthesized expression', ')', 1,
    '{ my $x = (1; }',      'parenthesized expression', ')', 1,
;

plan @goals / 4 + 9;

for @goals -> $code, $what, $goal, $line {
    try EVAL $code;
    my $message = $! ?? $!.message !! '';
    ok $message.contains("Unable to parse expression in $what; couldn't find final '$goal'")
        && $message.contains("(corresponding starter was at line $line)"),
        $code.raku or diag $message;
}

throws-like 'f(1, 2', X::Comp::FailGoal, dba => 'argument list', goal => "')'";
throws-like "'abc", X::Comp::FailGoal, dba => 'single quotes';

# Not a bracket left open.
for '(1 2)', 'my @a; @a[1 2]', 'my %h; %h{1 2}' -> $code {
    throws-like $code, X::Syntax::Confused, message => /'Two terms in a row'/;
}
throws-like 'sub f(Int $x', X::Syntax::Malformed, message => /'Malformed parameter'/;
throws-like 'my ($x, $y', X::Syntax::Malformed, message => /'Malformed parameter'/;
throws-like '[(1 +)]', Exception, message => /'Missing required term after infix'/;
throws-like 'q{abc', X::AdHoc, message => /"Couldn't find terminator"/;

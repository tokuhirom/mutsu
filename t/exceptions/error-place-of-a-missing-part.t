use Test;

# What a compile error says and where it points: the excerpt in front of the
# marker is compared, in addition to the message.

sub report(Str $code, Str $message, Str $pre) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    subtest $code.raku, {
        plan 2;
        is ($error.?message // '').words.join(' '), $message, 'message';
        is ($error.?pre // '').subst('<BOL>', ''), $pre, 'place';
    }
}

# A block that is never closed
for 'my $x = { 1', 'say { 1', 'my @a = map { 1', '[1].map({ 1', '[1].map: { 1',
    'my $x = -> { 1', 'my $x = sub { 1', 'class A { method m { 1', 'if 1 { 2' -> $code {
    report $code, 'Missing block', $code;
}

# A signature without a block
report 'my $x = -> $a', 'Malformed parameter', 'my $x = -> $a';
report 'my $x = -> $a, 5', 'Malformed parameter', 'my $x = -> $a, 5';
report 'for 1 -> $a say 3', 'Malformed parameter', 'for 1 -> $a';
report 'if 1 -> $a foo { 1 }', 'Malformed parameter', 'if 1 -> $a';
report 'map -> $a say 1', 'Malformed parameter', 'map -> $a';
report 'with 1 -> $a;', 'Malformed parameter', 'with 1 -> $a';
report '(-> $a)', 'Missing block', '(-> $a';
report 'for 1 -> ;', 'Missing block', 'for 1 ->';
report 'my $x = ->', 'Missing block', 'my $x = ->';
report '-> $a --> Int;', 'Malformed return value', '-> $a --> ';
report 'sub f($a, ;) { }', 'Malformed parameter', 'sub f($a';
report 'sub f($a $b) { }', 'Malformed parameter', 'sub f($a';
report 'sub f(', 'Missing block', 'sub f(';

# Keywords that take a block and nothing else
report '{ QUIT say 1 } for 1', 'Missing block', '{ QUIT';
report '{ CATCH say 1 }', 'Missing block', '{ CATCH';
report '{ CONTROL }', 'Missing block', '{ CONTROL ';
{
    enum Signal <INT QUIT>;
    is QUIT, 'QUIT', 'an enum value named QUIT';
    is (CATCH => 1).key, 'CATCH', 'a pair with the key CATCH';
}

# Conditionals
report 'my $x = 1; say $x ?? 2 : 3', 'Please use !! rather than :', 'my $x = 1; say $x ';
report 'my $x = 1; say $x ?? 2 :: 3', 'Please use !! rather than ::', 'my $x = 1; say $x ';
report '(1 ?? 2 : 3)', 'Please use !! rather than :', '(1 ';
report 'say(1 ?? 2)', 'Confused: Found ?? but no !!', 'say(1 ';
report 'say 1 ?? 2, 3 !! 4',
    'Precedence of , is too loose to use inside ?? !!; please parenthesize', 'say 1 ';

# Operators
report 'say 1 + ;', 'Missing required term after infix', 'say 1 +';
report 'say 1 == ;', 'Missing required term after infix', 'say 1 ==';
report 'say 1 ~~ ;', 'Missing required term after infix', 'say 1 ~~';
report 'say 1 <> 2', 'Preceding context expects a term, but found infix > instead.', 'say 1 <>';
report 'say 1,, 2', 'Preceding context expects a term, but found infix , instead.', 'say 1,,';
report '[1,, 2]', 'Preceding context expects a term, but found infix , instead.', '[1,,';
is-deeply EVAL('my %h = a => 1; %h<a> ;'), 1, 'a subscript in angle brackets before a semicolon';

# Perl
report 'for my $x (1, 2) { }', 'This appears to be Perl code', 'for ';
report 'my $x; for $x (1, 2) { }', 'This appears to be Perl code', 'my $x; for ';
report 'for my @x (1, 2) { }', 'Missing block', 'for my @x';
report 'say $#x;', 'Unsupported use of $#x variable; in Raku please use @x.end', 'say $#x';
report 'do { 1 } while 0;',
    'Unsupported use of do...while. In Raku please use: repeat...while or repeat...until.',
    'do { 1 } while 0';

# An undeclared variable is shown behind the operator in front of it
my $undeclared = q[Variable '$qq' is not declared. Perhaps you forgot a 'sub' if this was ]
    ~ 'intended to be part of a signature?';
for 'say <HERE>$qq', 'say 1 +<HERE> $qq', 'say 1,<HERE> $qq', 'my $a =<HERE> $qq', 'if<HERE> $qq { }',
    'say 1 if<HERE> $qq', 'say <HERE>-$qq', 'say 1, <HERE>-$qq', 'say 1 + <HERE>-$qq',
    'say <HERE>! $qq', 'say <HERE>so not $qq', 'say <HERE>@$qq', 'say 1 +<HERE> @$qq',
    'my $y = 5; my $z = $y -<HERE> $qq', 'say "a, <HERE>$qq"', 'say "a {<HERE> $qq }"',
    'say 1 max<HERE> $qq', 'my %h = a =><HERE> $qq', 'sub f {<HERE> $qq }', 'say [+] <HERE>$qq',
    '"a" ~~ / <HERE>$qq /', "say 1,<HERE>\n  \$qq" -> $marked {
    my ($pre, $post) = $marked.split('<HERE>');
    report $pre ~ $post, $undeclared, $pre;
}

done-testing;

use Test;

# `<?before …>` / `<!after …>` / `<before …>` are look-arounds whatever the
# scope declares under those names: a lexical `&before` or `&after` changes
# nothing. Such a literal is matched through the `~~` regex-literal lane, which
# must bind `$/`, its captures and `$_` exactly as the general path does.
# Expected values are rakudo's.

plan 12;

{
    my sub before($x) { die "the lexical &before is not called" }
    my sub after($x)  { die "the lexical &after is not called" }
    my $s = 'price=42kg';
    ok $s ~~ / \d+ <?before 'kg'> /, 'a look-ahead ignores a lexical &before';
    is ~$/, '42', '... and binds $/';
    ok $s ~~ / <?after 'price='> (\d+) /, 'a look-behind ignores a lexical &after';
    is ~$0, '42', '... and binds its captures';
    nok $s ~~ / <!after '='> 4 /, 'a negated look-behind';
    ok $s ~~ / <before \d> /, 'the bare spelling';
    is $/<before>.Str, '', '... publishes its zero-width capture';
}

{
    my $s = 'ab12';
    my $m = $s ~~ / <?after <[a..z]>> (\d) /;
    isa-ok $m, Match, '~~ answers the Match';
    is $m.from, 2, 'at the first position after a letter';
    is ($s !~~ / <?before x> /), True, '!~~ answers the negated truth';
}

{
    $_ = 'topic';
    my $s = 'kg1';
    $s ~~ / <?before 'kg'> { is $_, 'kg1', '$_ is the subject inside the regex' } /;
    is $_, 'topic', 'and is restored after the match';
}

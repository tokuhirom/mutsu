use Test;

# `$str ~~ /literal/` runs through a dedicated VM lane (#19683). These pin
# the observable behaviour that lane must keep: the result value, `$/` and
# the capture variables, the topic, and the interpolated names.

plan 29;

sub run-all() {
    my $s = "key=42 rest";

    # Result values.
    isa-ok ($s ~~ / \d+ /), Match, 'a successful match answers the Match';
    is ~$/, '42', '$/ is bound to it';
    nok ($s ~~ / 'absent' /).defined, 'a failed match answers Nil';
    nok $/.defined, 'and resets $/';
    is ($s ~~ m/ 'absent' /), False, 'a failed m// answers False';
    is ($s !~~ / \d+ /), False, '!~~ answers the negated Bool on a match';
    is ($s !~~ / 'absent' /), True, '!~~ answers the negated Bool on a miss';

    # Captures from one match do not leak into the next.
    $s ~~ / (\w+) '=' (\d+) /;
    is ~$0, 'key', 'positional capture 0';
    is ~$1, '42', 'positional capture 1';
    $s ~~ / 'rest' /;
    nok $0.defined, 'a capture-free match clears $0';
    $s ~~ / $<k>=(\w+) '=' /;
    is ~$<k>, 'key', 'named capture';
    $s ~~ / \d+ /;
    nok $<k>.defined, 'a later match clears the named capture';

    # The topic.
    $_ = 'outer';
    $s ~~ / \d+ /;
    is $_, 'outer', 'the topic is restored after a code-free match';
    my $seen;
    $s ~~ / \d+ { $seen = $_ } /;
    is $seen, $s, 'a code block sees the LHS as the topic';
    is $_, 'outer', 'and the topic is restored afterwards';
    my $int = 42;
    my $seen-int;
    $int ~~ / 4 { $seen-int = $_ } /;
    ok $seen-int ~~ Str|Int, 'a non-Str subject still reaches the code block';

    # Interpolated names follow their current value.
    my @hits;
    for <alpha beta gamma> -> $needle {
        @hits.push(so "x beta y" ~~ / $needle /);
    }
    is-deeply @hits, [False, True, False], 'a Str interpolation is read per match';
    my @rx-hits;
    for / 'beta' /, / 'zeta' / -> $rx {
        @rx-hits.push(so "x beta y" ~~ / <$rx> /);
    }
    is-deeply @rx-hits, [True, False], 'a Regex interpolation is read per match';
    my $name = 'outer-name';
    {
        my $needle = 'beta';
        ok "x beta y" ~~ / $needle /, 'an interpolated local matches';
    }
    is $name, 'outer-name', 'an unrelated lexical is untouched';
    my @words = <foo beta>;
    ok "x beta y" ~~ / @words /, 'an array interpolation still matches';

    # Topic forms.
    $_ = "abc";
    ok / b /, 'a bare regex matches the topic';
    ok $_ ~~ / c /, 'an explicit topic LHS matches';
    for "q1", "q2" {
        ok $_ ~~ / q \d /, "matching the loop topic ($_)";
    }
    given "zz9" {
        when / \d / { pass 'when with a regex literal' }
        default { flunk 'when with a regex literal' }
    }

    # Destructive RHS is not this lane, but shares its end.
    my $t = "aaa";
    $t ~~ s/a/b/;
    is $t, 'baa', 's/// through ~~ still writes back';
    my $u = "hello";
    ok $u ~~ / l+ /, 'a match after a substitution';
    is ~$/, 'll', 'binds the new $/';
}

run-all();

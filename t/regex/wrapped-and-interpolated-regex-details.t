use Test;

# https://github.com/tokuhirom/mutsu/issues/24304

my @log;
sub log-of(&code) { @log = (); my $answer = code; ($answer, @log.join(' ')) }

# The wrapper of a rule runs at every position the rule is tried at.
{
    my regex g { D }
    &g.wrap(-> |c { @log.push('w'); callsame });
    is-deeply log-of({ ~('xyD' ~~ / <g> /) }), ('D', 'w w w'), '<g> tries each position';
    is-deeply log-of({ ~('xyD' ~~ / <&g> /) }), ('D', 'w w w'), '<&g> tries each position';
}
{
    my regex late { D }
    sub find($text) { ~($text ~~ / <late> /) }
    is-deeply log-of({ find('xD') }), ('D', ''), 'no wrapper yet';
    my $handle = &late.wrap(-> |c { @log.push('w'); callsame });
    is-deeply log-of({ find('xD') }), ('D', 'w w'), 'the same pattern once the rule is wrapped';
    &late.unwrap($handle);
    is-deeply log-of({ find('xD') }), ('D', ''), 'and once it is unwrapped';
}

# `@( )` takes a named regex, and one that closes over a variable.
{
    my regex g { D }
    is ~('xD' ~~ / x @(&g) /), 'xD', '@(&g)';
    is ~('xD' ~~ / x @(&g, 'q') /), 'xD', '@(&g, ...), the regex matches';
    is ~('xq' ~~ / x @(&g, 'q') /), 'xq', '@(&g, ...), the string matches';
    my @both = do { my $a = 'D'; /$a/ }, do { my $a = 'E'; /$a/ };
    is ~('xE' ~~ / x @(@both) /), 'xE', 'each regex keeps its own variables';
}

# `.subst-mutate` matches once.
{
    my regex g { { @log.push('in') } D }
    my $s = 'D';
    is-deeply log-of({ ~$s.subst-mutate(&g, 'q') }), ('D', 'in'), '.subst-mutate runs a code block once';
    is $s, 'q', 'and substitutes';
    my $t = 'xDD';
    is $t.subst-mutate(/D/, 'q', :g).raku,
        ('xDD'.match(/D/, :g)).raku, ':g answers the list of matches';
    is $t.subst-mutate(/z/, 'q', :g).raku, '()', ':g without a match';
    ok $t.subst-mutate(/z/, 'q') === Nil, 'Nil without a match';
}

# An INIT, and a statement of a class body, see a regex of the scope around them.
sub routine { my regex e { D }; INIT { @log.push(('D' ~~ &e).Str ~ &e.name) } }
class Body {
    my regex e { D }
    INIT { @log.push(('D' ~~ &e).Str ~ &e.name) }
    our $seen = &e.raku.trim;
}
role Role { my regex e { D }; INIT { @log.push(('D' ~~ &e).Str ~ &e.name) } }
my @from-init = INIT { @log.clone };
is @from-init, <De De De>, 'INIT in a routine, a class and a role';
is $Body::seen, 'regex e { D }', '&e in the body of a class';

done-testing;

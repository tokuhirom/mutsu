use Test;

# A role mixed into a regex copies it without its topic, so it is false, and
# it stringifies as the code object it is.

plan 22;

sub warned(&code) {
    my @told;
    my $answer = do {
        CONTROL { when CX::Warn { @told.push: .message.lines.head; .resume } }
        code();
    }
    @told, $answer;
}

my role R { method z { 1 } }

{
    my $r = /D/ but R;
    $_ = 'xD';
    nok ?$r, 'prefix ? of a regex with a role';
    nok $r.Bool, '.Bool';
    nok $r.so, '.so';
    ok !$r, 'prefix !';
    is ($r ?? 'yes' !! 'no'), 'no', 'as a condition';
    is-deeply ($_ ~~ $r).Str, 'D', 'it matches all the same';
    is <a D>.first(-> $x { /D/ but R }), Nil, 'the answer of a .first block';
    is-deeply <a D>.grep(-> $x { /D/ but R }).List, ('D',), 'the answer of a .grep block';
}

{
    my regex h { D }
    my $r = &h but R;
    my ($told, $answer) = warned { ~$r };
    is $answer, 'h', 'a named regex with a role stringifies as its name';
    like $told[0], /^ 'Regex+{R} object coerced to string'/, 'with the warning of its type';
    ($told, $answer) = warned { $r.Str };
    is $answer, 'h', 'and by .Str';
    is $told.elems, 1, 'with the warning';
}

{
    my regex h { D }
    &h.wrap(-> |c { callsame });
    $_ = 'xD';
    nok ?&h, 'a wrapped named regex';
    my ($told, $answer) = warned { ~&h };
    is $answer, 'h', 'its name';
    like $told[0], /^ 'Regex+{Routine::Wrapped} object coerced to string'/, 'its type';
}

{
    my $r = /D/ but role { method Str { 'S' }; method Bool { True } };
    is ~$r, 'S', "the role's own Str";
    ok ?$r, "the role's own Bool";
    ok $r.so, '.so asks it';
    nok $r.not, 'and .not';
    nok (3 but role { method Bool { False } }).so, '.so of a number whose role is false';
    ok (3 but role { method Bool { False } }).not, '.not of it';
    nok (sub { } but role { method Bool { False } }).so, '.so of a sub whose role is false';
}

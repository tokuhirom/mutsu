use Test;

# What a bracket or quote that is never closed is reported as: the line it
# opens on, the place the parse stopped, and brackets inside a regex.
plan 13;

sub stderr-of(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

like stderr-of("say 1;\nsay (1,\n2"), /'starter was at line 2)'/, 'the line of an open parenthesis is shown';
like stderr-of("say 1;\nsay 'abc"), /'starter was at line 2)'/, 'the line of an open quote is shown';
like stderr-of('say q{abc'), /'terminator }' .* 'at -e:1'/, 'an open q{ } form has a position';
like stderr-of('my %h; say %h<a'), /'quote-words subscript' .* 'at -e:1'/, 'an open word subscript has a position';

for '/a[b/', ']', '/a(b/', ')', '/a [b (c)/', ']', '/a (b [c]/', ')' -> $code, $goal {
    my $ok = try { EVAL $code; True };
    my $e = $!;
    ok $e ~~ X::Comp::FailGoal && $e.message.contains("couldn't find final '$goal'"),
        "$code does not close its group";
}

ok 'ab]' ~~ /a [b ']']/, 'a quoted bracket does not close a group';
ok 'a]' ~~ /a [<[\]]>]/, 'nor does one in a character class';
is ('abab' ~~ /[ab]+/).Str, 'abab', 'a closed group still matches';
ok 'ab' ~~ /[a <?{ q["] eq '"' }>] b/, 'nor does the text of a quote in a code block';
ok 'a' ~~ /[a <?{ 'x]' ~~ m{"]"} }>]/, 'or that of a nested regex';

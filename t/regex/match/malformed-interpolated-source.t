use v6;
use Test;

# The string that `<$var>` or `<@var>` reads as regex source is compiled, so a
# syntax error in it dies (#25067).

plan 16;

sub refused(Str $source, $type, $message, Str $why) {
    try "foo" ~~ /<$source>/;
    isa-ok $!, $type, "$why: the type";
    like $!.message, $message, "$why: the message";
}

refused 'a **', X::Syntax::Regex::SolitaryQuantifier, /'Quantifier quantifies nothing'/, 'a quantifier without an atom';
refused 'a - b', X::Comp::Group, /'Unrecognized regex metacharacter -'/, 'a bare metacharacter';
refused 'a|', X::Syntax::Regex::NullRegex, /'Null regex not allowed'/, 'an empty alternative';
refused '(a', X::Comp::FailGoal, /'couldn\'t find final'/, 'an open group';

{
    my @sources = 'b', 'a **';
    dies-ok { "foo" ~~ /<@sources>/ }, 'in an element of an array';
}

{
    my $source = 'a **';
    try "foo" ~~ /<$source>/;
    like $!.gist, /'===SORRY!===' .* 'anon regex {  a **'/, 'the report shows the unit of the source';
    ok $!.is-compile-time, 'it is a compile-time error';
}

# `Test` turns the check for code off in rakudo, so this one is a program of
# its own.
{
    my $program = 'my $source = q[a { 5 }]; "foo" ~~ /<$source>/';
    my $proc = run $*EXECUTABLE, '-e', $program, :err;
    my $report = $proc.err.slurp(:close);
    like $report, /'===SORRY!===' .* 'Prohibited regex interpolation'/, 'the refusal of code is reported the same way';
    like $report, /'anon regex {  a ' .* '{ 5 }'/, 'at the code';
}

{
    my $source = 'f (o) o  # a comment
        ';
    ok "foo" ~~ /<$source>/, 'a well-formed source matches';
    ok "foo" ~~ /<$source>/, 'and matches again';
    my @sources = 'x', '<[a..f]> \w+';
    is ~("foo" ~~ /<@sources>/), 'foo', 'so does one in an array';
}

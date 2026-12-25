use Test;

# A closing bracket that nothing in the regex opened ends the regex there, and
# the error names what was not closed (#24291).

my sub refused($code, $class, $text, :$line = 1) {
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    subtest $code.raku => {
        plan 3;
        is $error.^name, $class, 'class';
        ok ($error ?? $error.message !! '').contains($text), 'message'
            or diag $error.message;
        is ($error ?? $error.line !! 0), $line, 'line';
    }
}

my constant AdHoc = 'X::Comp::AdHoc';
my constant FailGoal = 'X::Comp::FailGoal';
my constant Malformed = 'X::Syntax::Malformed';
my constant slash = "Unable to parse regex; couldn't find final '/'";
my constant square = "metachar:sym<[ ]>; couldn't find final ']' (corresponding starter was at line 1)";
my constant round = "metachar:sym<( )>; couldn't find final ')' (corresponding starter was at line 1)";

my @refused =
    # Outside of every group: the end of the regex is missing.
    ('/a)/', AdHoc, slash),
    ('/a]/', AdHoc, slash),
    ('/a}/', AdHoc, slash),
    ('/ ab> /', AdHoc, slash),
    ('/<[a]>>/', AdHoc, slash),
    ('/ a+ ) /', AdHoc, slash),
    ('/ :i a) /', AdHoc, slash),
    ('"x".subst(/a)/, "b")', AdHoc, slash),
    ('m/a)/', AdHoc, "Couldn't find terminator / (corresponding / was at line 1)"),
    ('m:g/a)/', AdHoc, "Couldn't find terminator / (corresponding / was at line 1)"),
    ('ms/a)/', AdHoc, "Couldn't find terminator / (corresponding / was at line 1)"),
    ('rx{a)}', AdHoc, "Couldn't find terminator } (corresponding \{ was at line 1)"),
    ('rx (a])', AdHoc, "Couldn't find terminator ) (corresponding ( was at line 1)"),
    ('s/a)/b/', AdHoc, "Couldn't find terminator /"),
    ('S/a)/b/', AdHoc, "Couldn't find terminator /"),
    ('ss/a)/b/', AdHoc, "Couldn't find terminator /"),
    ('s{a)} = "b"', AdHoc, "Couldn't find terminator }"),
    # Inside a group: the end of the group is.
    ('/(a])/', FailGoal, round),
    ('rx/[a)]/', FailGoal, square),
    ('rx/(a>)/', FailGoal, round),
    ('/ [ ( a ] ) /', FailGoal, round),
    ('/ a [b | c)] /', FailGoal, square),
    ('my token t { [a)] }', FailGoal, square),
    ('my $r = regex { [a)] }', FailGoal, square),
    # The body of a declaration.
    ('my token t { a) }', Malformed, 'Malformed token'),
    ('my regex t { a) }', Malformed, 'Malformed regex'),
    ('grammar { rule x { a] } }', Malformed, 'Malformed rule'),
    ('my $r = token { a) }', Malformed, 'Malformed token'),
    # Brackets that only stand in a string, a class, a comment or code.
    (Q｢/ 'x)' [ "b]" <[)]> a) ] /｣, FailGoal, square),
    (Q｢/ <?before ")"> ) /｣, AdHoc, slash),
    (Q｢/ {")"} ] /｣, AdHoc, slash),
    (Q｢/ <( a )> ) /｣, AdHoc, slash),
    (Q｢/ << a >> ) /｣, AdHoc, slash),
    (Q｢/ $<x>=[a] ) /｣, AdHoc, slash);

plan @refused + 7;

refused |$_ for @refused;
refused "/ a # )\n ) /", AdHoc, slash, line => 2;
refused "m/a\nb)/", AdHoc, "(corresponding / was at line 1)", line => 2;

# What stands in the pattern of `S///` is checked as in `s///`.
refused 'S/a-/b/', 'X::Syntax::Regex::UnrecognizedMetachar', 'Unrecognized regex metacharacter -';

# The brackets that are fine.
is ~('a)' ~~ / a ')' /), 'a)', 'a quoted closer';
is ~('a)' ~~ / a \) /), 'a)', 'an escaped closer';
is ~('a)' ~~ / a <[)\]}>]> /), 'a)', 'closers in a character class';
is ~('ab' ~~ / <( a )> b /), 'a', 'capture markers';

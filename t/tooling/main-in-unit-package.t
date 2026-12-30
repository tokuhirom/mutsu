use v6;
use lib 'roast/packages/Test-Helpers/lib';
use Test;
use Test::Util;

# The program calls the `MAIN` of its outermost scope. One behind a
# `unit module NS;` is a lexical of that package, which nothing calls. The test of
# Getopt::Subcommands is such a file: it imports a `MAIN` and calls `RUN-MAIN`
# itself (#25538).

plan 13;

my %lib = :compiler-args['-I', $*PROGRAM.parent(2).add('lib').absolute];

for <package module class grammar> -> $kind {
    is_run "unit $kind NS; sub MAIN(\$x) \{ say 'main' \}; say 'mainline'",
        { out => "mainline\n", err => '', status => 0 },
        "a MAIN of a unit $kind, which needs an argument";
}

is_run 'unit module NS; multi MAIN() { say "main" }; say "mainline"',
    { out => "mainline\n", err => '', status => 0 }, 'a multi';
is_run 'unit module NS; proto MAIN(|) {*}; multi MAIN() { say "main" }; say "mainline"',
    { out => "mainline\n", err => '', status => 0 }, 'a proto';
is_run 'use Test; unit module NS; sub MAIN() { say "main" }; say "mainline"',
    { out => "mainline\n", err => '', status => 0 }, 'behind the use of another module';
is_run 'unit module NS; use ExportedMain; say "mainline"',
    { out => "mainline\n", err => '', status => 0 }, |%lib, 'a MAIN imported into the package';
is_run 'unit module NS; sub MAIN() { say "main" }; RUN-MAIN(&MAIN, Nil)',
    { out => "main\n", err => '', status => 0 }, 'an explicit RUN-MAIN calls it';
is_run 'unit module NS; sub MAIN() { say "main" }; LEAVE say "leave"; END say "end"',
    { out => "leave\nend\n", err => '', status => 0 }, 'the phasers of the program run';

is_run 'sub MAIN() { say "main" }; unit module NS; say "mainline"',
    { out => "mainline\nmain\n", err => '', status => 0 }, 'a MAIN ahead of the package is called';
is_run 'sub MAIN() { say "main" }; module NS { say "mainline" }',
    { out => "mainline\nmain\n", err => '', status => 0 }, '... and one beside a package block';
is_run 'use ExportedMain; unit module NS; say "mainline"',
    { out => "mainline\nhello x\n", err => '', status => 0 }, |%lib, :args['greet', 'x'], 'one imported ahead of the package';

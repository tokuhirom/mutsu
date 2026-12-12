use v6;
use Test;

# A top-level `use` the parse loaded no longer ends the undeclared-routine
# check: the loaded module says what the `use` imports (its exported routines,
# constants, enum values and types under the `use`'s tags), so any other bare
# call is `Undeclared routine` at CHECK time, before anything runs, as on
# rakudo (#21406). Each case runs a child process; the expectations are
# rakudo's.

plan 13;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-I', 't/lib', '-e', $code, :out, :err;
    %(exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

for 'nonexist', 'a routine declared nowhere',
    'hidden-helper', "a `my sub` of the module",
    'tagged', 'a routine exported under a tag the use does not name'
    -> $name, $what {
    my %r = run-code("use UndeclaredAfterUse; say 'ran'; say $name 2");
    nok %r<out>.contains('ran'), "$what: nothing runs";
    ok %r<err>.contains("Undeclared routine") && %r<err>.contains($name),
        "$what: Undeclared routine, naming it";
    isnt %r<exitcode>, 0, "$what: the compile fails";
}

{
    my %r = run-code(q:to/CODE/);
        use UndeclaredAfterUse;
        say shown 2;
        say answer;
        say light;
        say Shade;
        CODE
    is %r<out>, "4\n42\nlight\n(Shade)\n", 'what the use imports is declared';
    is %r<exitcode>, 0, 'and the program runs';
}

{
    my %r = run-code(q:to/CODE/);
        use UndeclaredAfterUse :extra;
        say tagged 3;
        CODE
    is %r<out>, "3\n", 'a routine under the tag the use names is declared';
}

{
    my %r = run-code(q:to/CODE/);
        use UndeclaredAfterUse;
        say 'ran';
        nonexist;
        CODE
    nok %r<out>.contains('ran'), 'a bare term nothing declares is reported too';
}

use Test;

plan 6;

# A `BEGIN` in a regex literal's code block runs once, at parse time, also
# when the matcher compiles the code block from the pattern text instead of
# the tree: under `:g` (`m:g//`, `.match(:g)`) and when the regex is
# interpolated as `<$r>` (#20868). The lift takes the `BEGIN` out of the text
# as well, and `.raku` still shows the pattern as written. The expected
# output was checked against rakudo.

my $code = q:to/CODE/;
    my @log;
    my $n = 0;
    say "xxx" ~~ m:g/ x { BEGIN @log.push('m:g'); $n++ } /;
    say "xxx".match(/ x { BEGIN @log.push('match:g') } /, :g);
    my $r = / x { BEGIN @log.push('interp') } /;
    say "xxx" ~~ m/<$r>/;
    say "xyxy" ~~ m:g/ x { BEGIN @log.push('outer'); { BEGIN @log.push('inner') } } y /;
    say @log.join(',');
    say $n;
    CODE

my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close),
    "(｢x｣ ｢x｣ ｢x｣)\n(｢x｣ ｢x｣ ｢x｣)\n｢x｣\n(｢xy｣ ｢xy｣)\nm:g,match:g,interp,outer,inner\n3\n",
    'each BEGIN ran once, and the rest of its code block on every match';
nok $proc.err.slurp(:close).contains('kept in the prologue'), 'no BEGIN is reported kept';

my $counter = 0;
is ("xxx" ~~ m:g/ x { BEGIN $counter++ } /).elems, 3, 'm:g matched three times';
is $counter, 0, 'the BEGIN ran before the mainline assigned the counter';

my $shown = / x { BEGIN 1; 'y' } /;
is $shown.raku, q|/ x { BEGIN 1; 'y' } /|, '.raku shows the pattern as written';
is rx:i/ x { BEGIN 1 } /.raku, 'rx:i/ x { BEGIN 1 } /', '.raku of an adverbed literal too';

# vim: expandtab shiftwidth=4

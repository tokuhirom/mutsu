use Test;
use MONKEY-SEE-NO-EVAL;
plan 7;
# A plain Str receiver takes `$str.EVAL` straight to the EVAL routine (#22586);
# a user declaration of the method still wins.
is '1 + 2'.EVAL, 3, 'Str.EVAL evaluates the string';
my $x = 1;
'$x = 41 + $x'.EVAL;
is $x, 42, 'Str.EVAL writes a caller variable';
my $code = 'my $y = 5; $y * 2';
is $code.EVAL, 10, 'Str.EVAL of a variable';
throws-like { 'die "boom"'.EVAL }, Exception, message => 'boom', 'Str.EVAL rethrows';
my $r = ('3 +' ~ ' 4') but role { method EVAL { 'mixed' } };
is $r.EVAL, 'mixed', 'a mixed-in EVAL method wins';
my $p = run $*EXECUTABLE, '-e',
    'use MONKEY-TYPING; augment class Str { method EVAL { "augmented" } }; print "1 + 1".EVAL',
    :out, :err;
is $p.out.slurp(:close), 'augmented', 'an augmented Str.EVAL wins';
is EVAL('2 + 2'), 4, 'the EVAL routine is unaffected';

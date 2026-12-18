use Test;
use MONKEY-SEE-NO-EVAL;

# An EVAL unit retains its source syntax for `$*CU` only when its source
# spells code that runs while it compiles (#22586). Either way `$*CU` keeps
# working, and rebuilding it from the source reports no parse warning again.

plan 4;

is EVAL(q[my $cu; CHECK { $cu = $*CU.^name }; $cu]), 'RakuAST::CompUnit',
    'a CHECK phaser in the unit reads its $*CU';
is EVAL('3e0-4e0/5e0**6e0+7'), 3e0 - 4e0 / 5e0 ** 6e0 + 7,
    'an arithmetic unit, which retains no syntax, still evaluates';

my $code = q:to/CODE/;
    use MONKEY-SEE-NO-EVAL;
    sub f { $*CU.^name.chars }
    print EVAL 'f() ~ 1';
    CODE
my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
is $proc.err.slurp(:close), '', 'rebuilding $*CU repeats no warning of the unit';
ok $proc.out.slurp(:close).ends-with('1'), 'the unit gives its value';

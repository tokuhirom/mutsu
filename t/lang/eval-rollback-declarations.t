use Test;
use MONKEY-SEE-NO-EVAL;

# What an EVAL unit's declarations leave behind for its caller (ADR-22586 D4):
# a unit that declares nothing takes the rollback's fast path, one that does
# takes the full restore. Expected values are rakudo 2026.11's. The file runs
# again under MUTSU_EVAL_FULL_RESTORE=1 at its end, which must agree.

plan 24;

class Outer { method m { 'outer' } }
my $x = 41;

is EVAL('1 + 2'), 3, 'a unit that declares nothing';
is EVAL('class EvA { method m { "a" } }; EvA.m'), 'a', 'a class declared in the unit';
is (try EVAL('EvA.m')) // 'gone', 'a', 'an our-scoped class stays visible to a later EVAL';
is EVAL('role EvR { method r { "r" } }; class EvB does EvR {}; EvB.r'), 'r',
    'a role composed into a class in the unit';
is EVAL('enum EvE <p q>; q.value'), 1, 'an enum declared in the unit';
ok EVAL('subset EvS of Int where * > 3; 5 ~~ EvS'), 'a subset declared in the unit';
is EVAL('sub evf { "f" }; evf()'), 'f', 'a sub declared in the unit';
is (try EVAL('evf()')) // 'gone', 'gone', 'the sub does not leak to a later EVAL';
is EVAL('my class EvL { method m { "l" } }; EvL.m'), 'l', 'a my class declared in the unit';
is (try EVAL('EvL.m')) // 'gone', 'gone', 'the my class does not leak to a later EVAL';
is (try EVAL('class EvF is nonexistent-trait {}')) // 'failed', 'failed',
    'a class whose declaration dies';
is (try EVAL('class EvF { method m { "again" } }; EvF.m')) // 'gone', 'again',
    'the failed class can be declared again';
my $r = EVAL('role EvRet { method x { "ret" } }; EvRet');
is $r.^name, 'EvRet', 'a role the unit returns stays usable';
is EVAL('EVAL(q[class EvN { method m { "nested" } }; EvN.m]) ~ "/" ~ (1 + 1)'), 'nested/2',
    'a nested EVAL that declares inside one that does not';
is EVAL('$x + 1'), 42, 'a caller lexical';
is EVAL('Outer.m'), 'outer', 'a caller class';
is EVAL('1 + 1') + EVAL('class EvT {}; 2'), 4, 'a declaring unit after one that does not';
{
    my $y = 5;
    is EVAL('class EvInner { method m { "inner" } }; EvInner.m ~ $y'), 'inner5',
        'a class declared in a unit called from a block';
    is EVAL('$y * 2'), 10, 'a block lexical after a declaring unit';
}
sub f($z) { EVAL('$z ~ "!"') }
is f('sub'), 'sub!', 'an EVAL in a routine sees its parameter';
is Outer.m, 'outer', 'the caller class is intact';
is (try EVAL('EvA.m')) // 'gone', 'a', 'the class is still there after the other units';
is (try EVAL('EvL.m')) // 'gone', 'gone', 'the my class is still gone';

# The same file with the fast paths off agrees.
if %*ENV<MUTSU_EVAL_ROLLBACK_NESTED> || $*VM.name ne 'mutsu' {
    pass 'nested run, or not running under mutsu';
}
else {
    my %env = %*ENV;
    %env<MUTSU_EVAL_FULL_RESTORE> = '1';
    %env<MUTSU_EVAL_ROLLBACK_NESTED> = '1';
    my $proc = run $*EXECUTABLE.absolute, $?FILE, :out, :err, :%env;
    my $out = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    ok $proc.exitcode == 0 && $out !~~ /^^ 'not ok'/,
        'the full rollback (MUTSU_EVAL_FULL_RESTORE=1) passes the same checks';
}

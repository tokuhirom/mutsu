# What a program sees of the EVAL around an expression that names nothing
# (ADR-23291 D3): the unit's name, its frames and its place in a backtrace.
use Test;
use MONKEY-SEE-NO-EVAL;

plan 8;

my ($file, $line);
sub postfix:<!>($n) {
    given callframe(1) { $file = .file; $line = .line }
    $n
}

'3!'.EVAL;
like $file, /'EVAL_' \d+ $/, 'the operator is called from the EVAL unit';
is $line, 1, '... at its line';
EVAL "3 +\n4!";
like $file, /'EVAL_' \d+ $/, 'so it is through the EVAL routine';
is $line, 1, '... at the line its statement starts on';

sub number() { EVAL('$?FILE').match(/\d+ $/).Int }
{
    my $before = number;
    '3+4'.EVAL;
    '3!'.EVAL;
    is number() - $before, 3, 'every EVAL uses up a unit name';
}

sub postfix:<!!!>($n) { die "boom" }
{
    '3!!!'.EVAL;
    CATCH {
        default {
            my @units = .backtrace.list.map(*.file).grep(/'EVAL_' \d+ $/);
            is +@units, 1, 'the EVAL unit is in the backtrace of what it calls';
        }
    }
}

{
    my $dynamic is dynamic = 42;
    my @seen;
    sub postfix:<!!>($n) {
        @seen = CALLER::CALLER::<$dynamic>, CALLER::CALLER::CALLER::CALLER::<$dynamic>;
        $n
    }
    '3!!'.EVAL;
    nok @seen[0].defined, 'the frames between the unit and the call hold no lexicals';
    is @seen[1], 42, '... and the calling scope is behind them';
}

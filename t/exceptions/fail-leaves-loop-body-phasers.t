use Test;

plan 2;

# phasers of a loop body left by `fail`
{
    my @log;
    sub f { for 1, 2 { LEAVE @log.push('leave'); KEEP @log.push('keep'); UNDO @log.push('undo'); fail 'x' } }
    my $r = f();
    is $r.exception.message, 'x', '`fail` in a loop body leaves the routine';
    is-deeply @log.sort.List, ('leave', 'undo'), 'and runs LEAVE and UNDO of the body once';
}

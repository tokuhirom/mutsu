use Test;
use lib 't/lib';
BEGIN { plan 6 }

# A lexical a slang's `statement` action merges into the scope being parsed
# is a compile-time lexical of that whole scope (ADR-21813 §2.3): it is bound
# before the block runs, so an `ENTER` phaser, a statement before the merge,
# and a `BEGIN` after it (which runs while the unit is parsed) all see it.

use LetLexicalSlangUser;

{
    my $entered;
    {
        ENTER $entered = owner();
        let(:owner, 1);
    }
    is $entered, 'value of owner', 'an ENTER phaser of the block calls the merged routine';
}

{
    my $before = early();
    let(:early, 1);
    is $before, 'value of early', 'a statement before the merge calls it';
}

{
    let(:at-begin, 1);
    is BEGIN { at-begin() }, 'value of at-begin', 'a BEGIN after the merge calls it';
}

my $seen;
sub never-called {
    let(:in-sub, 1);
    BEGIN $seen = in-sub();
}
is $seen, 'value of in-sub', 'a BEGIN in a routine runs at parse time and sees it';

{
    my @runs;
    for 1..2 {
        ENTER @runs.push: per-loop();
        let(:per-loop, 1);
    }
    is-deeply @runs, ['value of per-loop', 'value of per-loop'],
        'an ENTER of a loop body sees it on each iteration';
}

my @routine-log;
sub with-enter {
    ENTER @routine-log.push: in-routine();
    let(:in-routine, 1);
}
with-enter();
is-deeply @routine-log, ['value of in-routine'], 'an ENTER of a routine sees it';

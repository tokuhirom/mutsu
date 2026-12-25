use Test;
use lib 't/lib';

# An `EVAL` in a block binds the routines the block declares for the EVAL's
# code. Neither that nor a closure that calls a routine may change which
# routine a name means elsewhere. Checked against rakudo.
plan 11;

{
    sub hf { 'own' }
    sub outside { hf() }
    sub nested { my $x = 1; { hf() } }
    my $closure = { hf() };
    {
        use HookExportsValues;
        EVAL '1';
        is outside(), 'own', 'a sub declared outside the block keeps its routine next to an EVAL';
        is nested(), 'own', 'so does a block in such a sub';
        is $closure(), 'own', 'and a closure';
        is EVAL('outside()'), 'own', 'also when the EVAL calls it';
    }
}

{
    sub hf { 'own' }
    sub outside { hf() }
    EVAL '1';
    { use HookExportsValues; is outside(), 'own', 'an EVAL before the block' }
    is outside(), 'own', 'and after the block';
}

{
    sub by-name($x) { use UseInBlockRerun; &::('uibr-inc')($x) }
    my &call = { by-name($_) };
    is call(1), 2, 'a by-name lookup in a sub finds the import of the sub, called from a closure';
    is (1..3).map({ by-name($_) }).join(','), '2,3,4', 'called from a map block';
    EVAL '1';
    is call(1), 2, 'after an EVAL';
    is uibr-inc(1), 'own 1', 'outside the sub the own routine answers';
    sub uibr-inc($x) { "own $x" }
}

{
    # The EVAL's own `constant` is bound after the sub is hoisted.
    is EVAL(q:to/CODE/), 'ok', 'a sub whose signature names a type alias is declared once';
        constant Alias = Int;
        sub typed(Alias $x --> Alias) { $x }
        EVAL 'typed(1)';
        typed(2) == 2 ?? 'ok' !! 'no'
        CODE
}

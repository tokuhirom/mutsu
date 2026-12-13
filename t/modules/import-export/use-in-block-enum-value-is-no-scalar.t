use Test;
use lib 't/lib';

# A block's `use` binds an exported enum's values as terms of the block, not
# as `$` scalars: the loaded unit lists them under their bare names, as it
# does a scalar `$x`, and the import tells the two apart (ADR-17558 §7.28).

plan 4;

{
    use UseInBlockRerunTypes;
    is UibrtGreen.value, 1, 'the enum value is a term of the block';
    is (try EVAL q[$UibrtGreen]) // 'none', 'none', 'no `$` scalar of that name is bound';
    is (try EVAL q[$UibrtRed]) // 'none', 'none', 'nor of its other values';
}

{
    use UseInBlockComputedStashVars;
    is $uibcsAlpha, 'UIBCSALPHA', 'a computed-key scalar export still binds as a scalar';
}

use v6;
use lib 't/lib';
use Test;

# A bare block is parsed twice, first as a hash composer. A `use` in it that
# brings a package declarator must not make the block's `BEGIN`s and
# declarations run in both parses (#9926).

plan 4;

{
    use RoleKindDeclarators;
    BEGIN %*ENV<DECLARATOR_BLOCK_RUNS> = (%*ENV<DECLARATOR_BLOCK_RUNS> // 0) + 1;
    is %*ENV<DECLARATOR_BLOCK_RUNS>, 1, 'a BEGIN of the block runs once';
    logged-role InBlock { method b { 'b' } }
    is (class :: does InBlock { }).b, 'b', '... and composes';
    logged-class ClassInBlock { method c { 'c' } }
    is ClassInBlock.c, 'c', 'a class of a declarator in the block';
    is how-log, 'new_type InBlock; add_method b; compose InBlock; new_type ClassInBlock',
        'each is built once';
}

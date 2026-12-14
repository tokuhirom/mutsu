use Test;
use lib 't/lib';

# A block's `use` binds the variables a module exports under computed export
# stash keys in the block (ADR-17558 §7.28): the loaded unit lists them, as
# rakudo's import installs them in the block's pad.

plan 7;

my $uibcsAlpha = 'outer';
sub outside { $uibcsAlpha }

{
    use UseInBlockComputedStashVars;
    is $uibcsAlpha, 'UIBCSALPHA', 'the block sees a computed-key export';
    is $uibcsBeta, 'UIBCSBETA', 'and every other one';
    is $uibcsPlain, 'plain', 'an `is export` variable still binds';
    is outside(), 'outer', 'a routine written outside the block sees its own variable';
}

is $uibcsAlpha, 'outer', 'the outer variable is back after the block';
is (try EVAL '$uibcsBeta') // 'gone', 'gone', 'the import is gone after the block';

my &c = do { use UseInBlockComputedStashVars; -> { $uibcsBeta } };
is c(), 'UIBCSBETA', 'a closure taken in the block keeps the import';

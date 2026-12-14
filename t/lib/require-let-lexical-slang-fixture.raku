# Fixture for t/modules/import-export/require-slang-from-own-use.t: a file
# loaded with `require` whose own `use` defines a slang (LetLexicalSlang's
# `statement` action) for the rest of the file (#22188).
use LetLexicalSlangUser;

{
    let(:answer, 42);
    $*REQUIRED-LET = answer;
}

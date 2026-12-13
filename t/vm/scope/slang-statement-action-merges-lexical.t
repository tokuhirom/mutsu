use Test;
use lib 't/lib';
use MONKEY-SEE-NO-EVAL;
BEGIN { plan 7 }

# A slang's `statement` action runs as each statement is parsed (ADR-21813):
# a lexical it merges into the scope being parsed with
# `$*R.current-scope.merge-generated-lexical-declaration` is visible to the
# statements after it in the same block, so a bareword names it. The slang
# here is defined by the `sub EXPORT` of the module the test `use`s.

use LetLexicalSlangUser;

{
    let(:owner, 1);
    is owner, 'value of owner', 'a merged routine is callable as a bareword after its statement';
    is owner.chars, 14, 'and as the invocant of a method call';
    {
        let(:owner, 2);
        is owner(), 'value of owner', 'an inner block declares its own';
    }
    let(:u-seed, 3);
    is u-seed, 'value of u-seed', 'a hyphenated name';
}

sub stderr-of(Str $code) {
    my $err = '';
    {
        my $*ERR = class :: { method print(*@a) { $err ~= @a.join }; method flush {} }.new;
        try EVAL $code;
    }
    $err
}

ok stderr-of(q:to/CODE/).contains('probe resolves to the routine probe'),
    use LetLexicalSlangUser;
    probe();
    CODE
    '$*R.resolve-lexical answers an imported routine with its value';

nok (try EVAL q:to/CODE/).defined, 'a sibling block does not see the name';
    use LetLexicalSlangUser;
    { let(:only-a, 1); }
    { say only-a; }
    CODE

ok stderr-of(q:to/CODE/).contains("shadows an existing 'helper'"),
    use LetLexicalSlangUser;
    { sub helper { 'real' }; let(:helper, 1); }
    CODE
    ':current-scope-only finds a sub of the same block';

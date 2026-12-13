# Helper for t/vm/scope/slang-statement-action-merges-lexical.t: its
# `sub EXPORT` defines LetLexicalSlang's slang for the importer, as
# BDD::Behave's does.
use LetLexicalSlang;

sub EXPORT() {
    engage-let-lexical-slang();
    Map.new(
        '&let' => &let,
        '&probe' => &probe,
    );
}

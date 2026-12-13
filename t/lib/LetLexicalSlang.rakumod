# Helper for t/vm/scope/slang-statement-action-merges-lexical.t: a slang
# whose `statement` action declares a lexical routine in the scope being
# parsed when it sees `let(:NAME, VALUE)` (the shape of BDD::Behave's
# `let-slang`). `engage-let-lexical-slang` is called from the `sub EXPORT` of
# LetLexicalSlangUser, so the slang is defined for that module's importer.
use nqp;

sub engage-let-lexical-slang() is export {
    my $original-actions := $*LANG.slang_actions('MAIN');
    my role LetLexicalActions {
        method statement(Mu $cursor is raw) {
            my $match := nqp::decont($cursor);
            nqp::findmethod($original-actions, 'statement')(self, $match);
            my $text = nqp::box_s(nqp::findmethod($match, 'Str')($match), Str);
            # What `$*R` answers for a routine the unit imported.
            if $text ~~ /^ \s* 'probe' \s* '(' / {
                my $declaration := $*R.resolve-lexical('&probe');
                my $value := nqp::isconcrete($declaration) ?? $declaration.compile-time-value !! Nil;
                note 'probe resolves to ', ($value ~~ Routine ?? "the routine {$value.name}" !! 'nothing');
            }
            if $text ~~ /^ \s* 'let' \s* '(' \s* ':' $<name>=<[\w\-]>+ / {
                my $name = ~$<name>;
                if nqp::isconcrete($*R.resolve-lexical('&' ~ $name, :current-scope-only)) {
                    note "let(:$name) shadows an existing '$name'";
                }
                my $value = "value of $name";
                $*R.current-scope.merge-generated-lexical-declaration(
                    RakuAST::VarDeclaration::Implicit::Constant.new(
                        :name('&' ~ $name), :value(anon sub () { $value })),
                    :resolver($*R), :force);
            }
        }
    }
    $*LANG.define_slang('MAIN', $*LANG.slang_grammar('MAIN'), $original-actions.^mixin(LetLexicalActions));
}

sub let(*@, *%) is export { Nil }
sub probe(*@) is export { Nil }

# Fixture for t/grammar/slang-takes-application-with-adverb.t: ``parts` and `whole`: statements
# EXPR` whose action reads the operands of a written `… && .<a>:exists`.
use v6.e.PREVIEW;
our role Grammar {
    token statement-control:sym<whole> { 'whole' <.end-keyword> <.ws> $<what>=<EXPR> }
    token statement-control:sym<parts> { 'parts' <.end-keyword> <.ws> $<what>=<EXPR> }
}
sub say-of(*@what) {
    RakuAST::Statement::Expression.new(
        expression => RakuAST::Call::Name.new(
            name => RakuAST::Name.from-identifier('say'),
            args => RakuAST::ArgList.new(|@what),
        ),
    )
}
our role Actions {
    method statement-control:sym<whole>(Mu $/) {
        self.attach: $/, say-of($/.hash<what>.ast);
    }
    method statement-control:sym<parts>(Mu $/) {
        my $ast := $/.hash<what>.ast;
        self.attach: $/, say-of($ast.left, RakuAST::StrLiteral.new(' '), $ast.right);
    }
}
sub EXPORT() {
    my $LANG := $*LANG;
    $LANG.define_slang('MAIN',
        $LANG.slang_grammar('MAIN').^mixin(Grammar),
        $LANG.slang_actions('MAIN').^mixin(Actions));
    BEGIN Map.new
}

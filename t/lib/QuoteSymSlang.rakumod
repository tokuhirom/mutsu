# Fixture for t/lang/quoting/slang-quote-sym-production.t (#21794, BioInfo's
# backtick literal): a `quote:sym<...>` production a slang adds is a term, and
# its action's node stands for it.
use nqp;

role QuoteSymGrammar {
    token quote:sym<` `> { '`' <tick-body> [ '`' || <.FAILGOAL: '`'> ] }
    token tick-body { <-[`]>* }
}

role QuoteSymActions {
    method quote:sym<` `>(Mu $/) {
        my $body := nqp::atkey(nqp::findmethod($/, 'hash')($/), 'tick-body');
        make RakuAST::StrLiteral.new($body.Str.flip);
    }
}

sub EXPORT(|) {
    $*LANG.define_slang(
        'MAIN',
        $*LANG.slang_grammar('MAIN').^mixin(QuoteSymGrammar),
        $*LANG.slang_actions('MAIN').^mixin(QuoteSymActions),
    );
    %( )
}

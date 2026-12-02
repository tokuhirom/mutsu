# Fixture for t/lang/parsing/slang-declarator-action-at-parse-time.t
# (ADR-19903): a `routine-declarator` slang whose grammar and actions are
# lexical roles of this module, activated the way Slangify does. Its action
# records each method it declares and mixes a role into the meta-object.
use nqp;
use experimental :rakuast;
module ParseTimeDeclaratorSlang {
    our @seen;
    role Counted is export { has $.count is rw = 0 }
}

my role Grammar {
    token routine-declarator:sym<counted> {
        'counted' <.end-keyword> <method-def=.key-origin('method-def', 'method')>
    }
}

my role Actions {
    method routine-declarator:sym<counted>(Mu $/) {
        my $method = nqp::atkey($/.hash, 'method-def').ast;
        @ParseTimeDeclaratorSlang::seen.push: 'counted';
        $method.meta-object does ParseTimeDeclaratorSlang::Counted;
        $method.meta-object.count = $method.meta-object.count + 1;
        self.DECLARATOR($/, $method);
    }
}

sub EXPORT() {
    my $LANG := $*LANG;
    $LANG.define_slang('MAIN',
        $LANG.slang_grammar('MAIN').^mixin(Grammar),
        $LANG.slang_actions('MAIN').^mixin(Actions));
    Map.new
}

# Fixture for t/lang/parsing/slang-declarator-proto-at-parse-time.t
# (#19949): a `routine-declarator` slang whose action records what the
# meta-object answers at parse time (its name, whether it is a dispatcher)
# and mixes a role into it, for a `proto` as for a plain method.
use nqp;
use experimental :rakuast;
module ParseTimeProtoDeclaratorSlang {
    our @seen;
    role Tagged is export { has $.tag is rw }
}

my role Grammar {
    token routine-declarator:sym<tagged> {
        'tagged' <.end-keyword> <method-def=.key-origin('method-def', 'method')>
    }
}

my role Actions {
    method routine-declarator:sym<tagged>(Mu $/) {
        my $method = nqp::atkey($/.hash, 'method-def').ast;
        my $routine = $method.meta-object;
        @ParseTimeProtoDeclaratorSlang::seen.push:
            $routine.name ~ ($routine.is_dispatcher ?? ' (dispatcher)' !! '');
        $routine does ParseTimeProtoDeclaratorSlang::Tagged;
        $routine.tag = $routine.name;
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

# Fixture for t/lang/parsing/slang-declarator-action-before-compose.t (#19948):
# the package declarator `collector`, whose HOW takes the routines
# ComposeCollectSlang's action registered when the package composes, as
# Qwiratry's `transformer` takes its molds.
use ComposeCollectSlang;

my class CollectorHOW is Metamodel::ClassHOW {
    has @.collected;
    method compose(Mu \type, |c) {
        @!collected = take-pending();
        callsame;
    }
}

my package EXPORTHOW {
    package DECLARE {
        constant collector = CollectorHOW;
    }
}

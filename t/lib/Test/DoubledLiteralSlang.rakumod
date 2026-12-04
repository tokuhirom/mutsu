# Fixture for t/modules/slang-test-namespace-module-activates.t (#20290): a
# module under `Test::` whose `sub EXPORT` activates a slang, as
# Test::Async::Decl's does. An Int literal reads as its text written twice.
use nqp;

my role Doubled {
    method numish(Mu $/) {
        self.attach: $/, ::("RakuAST::Constant").new(nqp::p6box_s($/.Str ~ $/.Str))
    }
}

sub EXPORT {
    $*LANG.refine_slang('MAIN', role {}, Doubled);
    BEGIN Map.new
}

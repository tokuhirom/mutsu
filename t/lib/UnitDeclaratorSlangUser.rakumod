# Fixture for t/modules/slang-declarator-in-loaded-module-warm-cache.t: a
# `unit module` whose packages declare their methods with a declarator slang
# and compose through a declarator HOW, one of them exported.
unit module UnitDeclaratorSlangUser;
use ComposeCollectSlang;
use ComposeCollectHOW;

collector Greeting is export {
    collected hello { 'hi' }
}

collector Farewell {
    collected bye { 'bye' }
    collected later { 'later' }
}

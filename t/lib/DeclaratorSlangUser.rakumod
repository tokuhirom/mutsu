# Fixture for t/modules/slang-declarator-in-loaded-module.t: a module whose
# own packages declare their methods with a declarator slang, and compose
# them through a declarator HOW (Qwiratry's `Aggregate::Sum` and `aggsub`).
use ComposeCollectSlang;
use ComposeCollectHOW;

collector Greeting is export {
    collected hello { 'hi' }
}

collector Farewell is export {
    collected bye { 'bye' }
}

# A role's BUILD sees the role body's variables for its class

A role body runs once per composing class, and its methods close over that
run's `my` variables. A role's `submethod BUILD` or `TWEAK` run by object
construction saw an empty copy instead, because the construction walk ran it
with the role, not the class, as its owner. It now runs in the class's scope
like the role's other methods (#21897).

OpenAPI::Model's `Element` role sets attributes in its `BUILD` through
`my %attr-lookup = ::?CLASS.^attributes(:local)...`, so
`OpenAPI::Model::Variable.new(...)` no longer dies.

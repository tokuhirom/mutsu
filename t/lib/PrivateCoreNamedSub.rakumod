# Fixture for t/modules/import-export/import-class-spelled-like-failure.t (#24725):
# a private sub of the module hides the builtin of its name inside the module.
my sub produce($a, $b) { "own $a $b" }
proto sub calls-produce(|) is export {*}
multi sub calls-produce($a, :$b) { produce($a, $b) }

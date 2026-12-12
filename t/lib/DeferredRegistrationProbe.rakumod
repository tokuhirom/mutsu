unit module DeferredRegistrationProbe;

# Plain, package-qualified routines: ADR-21203 defers their registration when
# this unit is served from the precompilation cache.
sub helper($x) { $x * 2 }
sub greet($who) { "hello, $who" }
sub unused-helper() { 'never called' }

sub uses-helper($x) is export { helper($x) + 1 }
sub greets($who) is export { greet($who) }
sub helper-code() is export { &helper }
sub helper-via-eval($x) is export { EVAL 'helper($x)' }

unit module DeferredMultiProbe;

# Multi candidates and exported routines: ADR-21203 slice 2 defers their
# registration when this unit is served from the precompilation cache.
multi sub kind(Int $x) is export { "Int $x" }
multi sub kind(Str:D $x) is export { "Str $x" }
multi sub kind(Mu $x) is export { "other" }

proto sub tally(|) is export {*}
multi sub tally() { 0 }
multi sub tally($x, *@rest) { 1 + tally(|@rest) }

multi sub inner(Int $x) { $x + 100 }
multi sub inner(Str $x) { "s$x" }
sub uses-inner($x) is export { inner($x) }

sub tagged($x) is export(:extra) { "tagged $x" }
multi sub tagged-multi(Int $x) is export(:extra) { "tm $x" }

sub never-called() is export { 'never' }

sub ret-typed(Int $x --> Str:D) is export { "r$x" }

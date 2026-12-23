unit module ModuleMultiUnits;

# Multi families called from another file
# (t/modules/module-multi-called-from-another-unit.t).
my $calls = 0;
constant TAG = 'module';
sub helper { 'module-helper' }

our proto sub kind($a, $b) is export {*}
multi sub kind(Int:D $a, $b) { "{TAG} int " ~ helper() }
multi sub kind(Str:D $a, $b) { "{TAG} str " ~ helper() }

our proto sub chain($a) is export {*}
multi sub chain(Int:D $a) { "int > " ~ callsame() }
multi sub chain(Any:D $a) { 'any' }

our proto sub count($a) is export {*}
multi sub count(Int:D $a) { ++$calls }
multi sub count(Str:D $a) { $calls }

our proto sub line-of($a) is export {*}
multi sub line-of(Int:D $a) { callframe(1).line }
multi sub line-of(Str:D $a) { callframe(1).line }

our proto sub again($a) is export {*}
multi sub again(Int:D $a) { samewith("from-{$a}") }
multi sub again(Str:D $a) { "{TAG} $a" }

# Unit-private: a file that declares its own `mine` never sees this one.
multi sub mine(Int:D $a) { 'module mine' }
multi sub mine(Str:D $a) { 'module mine str' }
our sub call-mine($a) is export { mine($a) }

our proto sub own-name($a) is export {*}
multi sub own-name(Int:D $a) { &?ROUTINE.name }
multi sub own-name(Str:D $a) { &?ROUTINE.name }

our proto sub filled(|) {*}
multi sub filled(Int:D $a, $b = @*filled.elems) { "filled int $b" }
multi sub filled(Str:D $a, $b = @*filled.elems) { "filled str $b" }

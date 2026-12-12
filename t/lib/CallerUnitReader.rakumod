unit module CallerUnitReader;

# Reads names from the compilation unit of its caller (t/vm/scope/caller-unit-pseudo-stash.t).
sub caller-finish() is export { CALLER::UNIT::<$=finish> }
sub caller-unit-var() is export { CALLER::UNIT::<$unit-var> }

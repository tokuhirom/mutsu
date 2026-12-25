unit module WarmPendingCodeAlias;

sub calls-inner($x) is export { inner($x) + 1 }
sub inner($x) is export { $x * 2 }
our &same-as-calls-inner is export = &calls-inner;

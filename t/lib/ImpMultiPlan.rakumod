# Used by t/modules/import-export/imported-multi-plan-table.t.
unit module ImpMultiPlan;
multi sub who(Int:D $a) is export { callframe(0).code.name }
multi sub who(Str:D $a) is export { 'str' }
multi sub caller-dyn(Int:D $a) is export { CALLERS::<$*DYN> }
multi sub caller-dyn(Str:D $a) is export { 'str' }
multi sub boom(Int:D $a) is export { die "boom $a" }
multi sub boom(Str:D $a) is export { 'str' }
multi sub early(Int:D $a) is export { return 'small' if $a < 2; 'big' }
multi sub early(Str:D $a) is export { 'str' }
multi sub badret(Int:D $a --> Str:D) is export { $a }
multi sub badret(Str:D $a --> Str:D) is export { $a }
multi sub w(Int:D $a where * > 1) is export { 'w' }
multi sub w(Int:D $a) is export { 'other' }
multi sub w(Str:D $a) is export { 'str' }
multi sub called(Int:D $a) is export { my $r = callsame; "int>$r" }
multi sub called(Any $a) is export { "any $a" }
multi sub tail(Int:D $a) is export { nextsame }
multi sub tail(Any $a) is export { "any $a" }
multi sub with-other(Int:D $a) is export { my $r = callwith($a + 10); "int>$r" }
multi sub with-other(Any $a) is export { "any $a" }
multi sub again(Int:D $a) is export { samewith("s$a") }
multi sub again(Str:D $a) is export { $a }
our $asked is export = 0;
multi sub counted(Int:D $a where { $asked++; $_ > 5 }) is export { 'big' }
multi sub counted(Str:D $a) is export { 'str' }
multi sub named(Int:D $a, Int:D :$k!) is export { "$a k$k" }
multi sub named(Str:D $a, Int:D :$k!) is export { "str k$k" }

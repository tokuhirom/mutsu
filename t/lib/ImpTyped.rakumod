unit module ImpTyped;
sub infix:<plus-op>($a, $b) { "mod-op {$a + $b}" }
my $counter = 100;
my $label = 'module';
sub helper(Int:D $a) { "module-helper $a" }
sub outer-label(Int:D $a) is export { "$label $a" }
sub bump(Int:D $a) is export { $counter = $counter + $a; $counter }
sub calls-helper(Int:D $a) is export { helper($a) }
multi sub which(Int:D $a) is export { "module-int $a" }
multi sub which(Str:D $a) is export { "module-str $a" }
multi sub wlabel(Int:D $a) is export { "$label int $a" }
multi sub wlabel(Str:D $a) is export { "$label str $a" }
multi sub whelp(Int:D $a) is export { helper($a) }
multi sub whelp(Str:D $a) is export { helper($a.chars) }
multi sub chain(Int:D $a) is export { 'int(' ~ callsame() ~ ')' }
multi sub chain(Any $a) is export { "any $a" }
multi sub private-pick(Int:D $a) { "module-private-int $a" }
multi sub private-pick(Str:D $a) { "module-private-str $a" }
sub run-private(Int:D $n) is export { my @r; @r.push(private-pick($_)) for ^$n; @r.join('|') }
multi sub where-pick(Int $a where * > 5) is export { "big $a" }
multi sub where-pick(Int $a) is export { "small $a" }
multi sub in-op(Int:D $a) is export { $a plus-op 1 }
multi sub in-op(Str:D $a) is export { $a.chars plus-op 1 }
sub who(Int:D $a) is export { &?ROUTINE.name ~ ' ' ~ $?PACKAGE.^name ~ " $a" }
sub boom(Int:D $a) is export { die "boom $a" }

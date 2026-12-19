unit module CrossUnitLight;

# Subs of another compilation unit, called qualified (`CrossUnitLight::f`) and
# imported, in the shapes the light call paths serve: plain positionals,
# `@`/`%` positionals with named parameters, and `:D` named parameters with a
# constant default. The file-scope lexicals must stay this unit's own.

my $count = 0;
my %cache;

our sub bump($n) { $count += $n; $count }
our sub count() { $count }

our sub length-calc(@a, @b, Bool:D :$mid-point = False, :$working-precision = Num) {
    my $key = @a.join(',') ~ '|' ~ @b.join(',') ~ "|$mid-point|" ~ $working-precision.^name;
    %cache{$key} //= %(:length(@b[0] - @a[0]), :$mid-point);
    %cache{$key}
}
our sub cache-size() { %cache.elems }

our sub push-to(@a, :$v = 1) { @a.push($v); @a.elems }

sub imported-calc(@a, Bool:D :$flag = False, :$k = 'x') is export { "{@a.elems}/$flag/$k" }
sub imported-pos($a, $b) is export { $a + $b }

our proto sub kind(|) {*}
our multi sub kind(Int $) { 'Int' }
our multi sub kind(Str $) { 'Str' }

# A native integer type object is an `Int` (NativeCall's `nativecast`).
our sub int-type(Int $t, $x) { $t.^name ~ ':' ~ $x }

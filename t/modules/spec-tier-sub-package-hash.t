# A sub's compiled body reads a `%` variable of the package block around it
# or of the file (ADR-22989). No `use Test`: it would keep the light sub calls off.
use lib $?FILE.IO.parent(3).add('t/fixtures/spec-tier-sub-package-hash/lib').Str;
use SpecTierFileHash;
use SpecTierUnitHash :unit;

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    ++$n;
    my $ok = $got eqv $expected;
    ++$failed unless $ok;
    say ($ok ?? "ok" !! "not ok") ~ " $n - $what";
    note "# got $got.raku(), expected $expected.raku()" unless $ok;
}
say "1..21";

module Cache {
    my %seen;
    my %other = a => 1, b => 2;
    my $misses = 0;

    our sub look($a, $b) {
        my $key = $a ~ '|' ~ $b;
        return %seen{$key} if %seen{$key}:exists;
        $misses++;
        %seen{$key} = $a + $b;
        return %seen{$key};
    }
    our sub peek($k) { return %other{$k} }
    our sub has($k) { return %other{$k}:exists }
    our sub lacks($k) { return %other{$k}:!exists }
    our sub clear() { %seen = %() }
    our sub replace(%with) { %other = %with }
    our sub misses() { $misses }
    our sub whole($x) { my $h = %other; return $h.elems + $x }
    our sub mid($k) {
        my $before = %other{$k};
        replace({ a => $before + 1, b => 2 });
        my $after = %other{$k};
        return $before ~ '-' ~ $after;
    }
}

my $sum = 0;
$sum += Cache::look($_ % 7, 3) for ^900;
check $sum, (^900).map({ $_ % 7 + 3 }).sum, 'the cached values are the computed ones';
check Cache::misses(), 7, 'each key is computed once';
Cache::clear();
$sum = 0;
$sum += Cache::look($_ % 7, 3) for ^900;
check Cache::misses(), 14, 'a body sees the hash emptied by an assignment';

$sum = 0;
$sum += Cache::peek($_ %% 2 ?? 'a' !! 'b') for ^900;
check $sum, 1350, 'an element read';
my $t = 0;
for ^900 { $t++ if Cache::has($_ %% 3 ?? 'a' !! 'zz') }
check $t, 300, ':exists';
$t = 0;
for ^900 { $t++ if Cache::lacks($_ %% 3 ?? 'a' !! 'zz') }
check $t, 600, ':!exists';

# The caller's own variable of the same name is not the sub's.
sub caller-own() {
    my %other = a => 100, zz => 1;
    my $s = 0;
    for ^900 { $s += Cache::peek('a') }
    my $z = 0;
    for ^900 { $z++ if Cache::has('zz') }
    return $s + $z + 0 * %other<a>;
}
check caller-own(), 900, "a caller's variable of the same name is not read";

$sum = 0;
for ^900 { $sum += Cache::whole(1) }
check $sum, 2700, 'the hash as a value';

Cache::replace({ a => 5, c => 6 });
$sum = 0;
$sum += Cache::peek('a') for ^900;
check $sum, 4500, 'a replaced hash';
check Cache::has('b'), False, 'a key the replaced hash does not have';

my $last;
$last = Cache::mid('a') for ^600;
check $last, '604-605', 'an assignment made by a call in the body is seen after it';

# Two packages with a variable of the same name.
module One { my %v = k => 1; our sub get($k) { return %v{$k} } }
module Two { my %v = k => 2; our sub get($k) { return %v{$k} } }
$sum = 0;
for ^900 { $sum += One::get('k') * 10 + Two::get('k') }
check $sum, 10800, 'each package has its own';

# Inside the package's own nested block.
module Nested {
    my %h = x => 1;
    our sub get($k) { return %h{$k} }
    our sub shadowed($k) { my %h = x => 9; return %h{$k} }
}
$sum = 0;
for ^900 { $sum += Nested::get('x') + Nested::shadowed('x') }
check $sum, 9000, "the sub's own variable comes first";

# A file-scope variable.
my %top = q => 3;
sub top($k) { return %top{$k} }
$sum = 0;
for ^900 { $sum += top('q') }
%top<q> = 4;
for ^900 { $sum += top('q') }
check $sum, 6300, 'a variable of the program itself';

# Loaded modules, one without a package and one `unit module`.
$sum = 0;
$sum += file-look($_ % 5, 2) for ^900;
check $sum, 3600, 'a file-scope cache of a loaded module';
check file-misses(), 5, 'each of its keys is computed once';
file-clear();
file-look($_ % 5, 2) for ^900;
check file-misses(), 10, 'it is seen emptied';
$sum = 0;
$sum += look($_ % 5, 2) for ^900;
check $sum, 3600, 'a cache of a unit module';
SpecTierUnitHash::clear();
look($_ % 5, 2) for ^900;
check SpecTierUnitHash::misses(), 10, 'it is seen emptied too';

my %named = k => 'program';
sub named-caller() {
    my %named = k => 'routine';
    my $r;
    $r = file-named('k') for ^900;
    return $r ~ %named<k>;
}
check named-caller(), 'moduleroutine', "a module's sub does not read the program's variable";

# From several threads.
my @r = (^4).map({ start { my $s = 0; $s += Cache::peek('b') + file-named('k').chars for ^500; $s } });
check (await @r).join(','), '4000,4000,4000,4000', 'read from threads';
exit $failed ?? 1 !! 0;

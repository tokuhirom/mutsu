unit module OwnFamilyCalls;

# Candidates whose bodies call their own family.
my multi sub insert(\list, $n, :$at!) is export { list.push("$n@$at"); $at }
my multi sub insert(\list, $n, :$force) is export {
    my $at := list.elems;
    $force ?? insert(list, $n, :$at) !! 'no'
}
my multi sub insert(\list, $n, **@also, :$force) is export {
    insert(list, $n, :$force) ~ "+@also[]"
}

my proto sub count(|) is export {*}
my multi sub count(Int $n) { $n > 0 ?? 1 + count($n - 1) !! count('end') }
my multi sub count(Str $s) { 100 }

my multi sub again(Int $n) is export { $n > 3 ?? "int $n" !! samewith($n + 1) ~ '.' }
my multi sub again(Str $s) is export { again($s.chars) ~ " $s" }

my $calls = 0;
my multi sub tally(Int $n) is export { $calls++; $n ?? tally($n - 1) !! $calls }
my multi sub tally(Str $s) is export { my $c = { tally(+$s) }; $c() }

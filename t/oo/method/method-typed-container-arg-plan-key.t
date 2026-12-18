use Test;

# A method call that passes a typed container (`has C %.children`,
# `my Int @a`) goes through the method-call plan cache keyed by the
# container's type metadata. The binding must still see that metadata, and a
# call with a differently typed or untyped container at the same site must
# not replay the plan decided for another one.

plan 12;

class C { has $.n }
class T {
    has C %.children;
    has Int @.nums;
    method keep($h) { $h }
    method hash-of(%h) { %h.of.^name }
    method want-int(Int %h) { %h.elems }
    method arr-of(@a) { @a.of.^name }
    method store(%h) { %h<new> = C.new(n => 9); %h.elems }
}

my $t = T.new;
$t.children<a> = C.new(n => 1);
$t.nums.push: 1, 2;
my %plain = a => 1;
my Int %ints = x => 1;
my $r;

for ^200 { $r = $t.hash-of($t.children) }
is $r, 'C', 'typed hash attribute keeps its element type through a % parameter';

for ^200 { $r = $t.keep($t.children).of.^name }
is $r, 'C', 'typed hash attribute keeps its element type through a $ parameter';

my @seen;
for ^200 -> $i { @seen.push: $t.hash-of($i %% 2 ?? $t.children !! %plain) }
is @seen.unique.sort.join(','), 'C,Mu', 'one site alternating typed and untyped hashes reads each';

@seen = ();
for ^200 -> $i { @seen.push: $t.hash-of($i %% 2 ?? $t.children !! %ints) }
is @seen.unique.sort.join(','), 'C,Int', 'one site alternating two typed hashes reads each';

for ^200 { $r = $t.want-int(%ints) }
is $r, 1, 'Int-typed hash binds to an Int %h parameter';

my $ok = 0;
my $died = 0;
for ^200 -> $i {
    try { $t.want-int($i %% 2 ?? %ints !! $t.children); $ok++; CATCH { default { $died++ } } }
}
is $ok, 100, 'matching typed hash binds every time';
is $died, 100, 'mismatched typed hash at the same site is rejected every time';

for ^200 { $r = $t.arr-of($t.nums) }
is $r, 'Int', 'typed array attribute keeps its element type through a @ parameter';

for ^200 { $r = $t.store($t.children) }
is $r, 2, 'a store through the parameter reaches the attribute';
is $t.children<new>.n, 9, 'the stored element is the one written';
dies-ok { $t.children<bad> = 42 }, 'the attribute still checks its element type';

my $bad = 0;
for ^50 { try { $t.store(%ints); CATCH { default { $bad++ } } } }
is $bad, 50, 'storing a C into an Int-typed hash through the parameter dies';

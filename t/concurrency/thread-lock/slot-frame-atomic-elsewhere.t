use Test;

# ADR-19693 item 3 / ADR-18393: an atomic variable elsewhere in the program
# refuses the slot frame only for a method whose own slots could be it. These
# pin that the methods still answer right either way.

plan 9;

my atomicint $hits = 0;
$hits⚛++ for ^3;
is $hits, 3, 'the atomic counter works';

class C {
    has $.x = 5;
    has atomicint $.count = 0;
    method m3($a) { $a + 1 }
    method plus-x($a) { $a + $!x }
    method bump() { $!count⚛++ }
    method read-count() { $!count }
    method same-name($hits) { $hits * 2 }
}

my $o = C.new;
is $o.m3(41), 42, 'a leaf method with an atomic elsewhere';
is $o.plus-x(1), 6, 'an attribute read with an atomic elsewhere';
my $s = 0;
$s += $o.m3($_) for ^100;
is $s, 5050, 'repeated calls';

$o.bump for ^4;
is $o.read-count, 4, 'an atomicint attribute reads its current value';
is $o.count, 4, 'the accessor agrees';

is $o.same-name(21), 42, 'a parameter spelled like the atomic';
is $hits, 3, 'the atomic is untouched by the same-named parameter';

my @r = await (^4).map: -> $t {
    start { my $acc = 0; $acc += $o.m3($_) for ^500; $hits⚛++; $acc }
};
is-deeply @r, [125250 xx 4], 'concurrent calls while an atomic is bumped';

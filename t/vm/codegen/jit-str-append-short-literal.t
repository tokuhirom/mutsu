use Test;

# A JIT loop's `$s ~= "lit"` with a literal of at most 7 bytes stores the
# literal's packed word straight into the held buffer's spare capacity, and
# grows the buffer on its slow path. The string must hold exactly the
# appended text across every growth, for every literal length and for
# multi-byte UTF-8.

plan 8;

sub build(Str $lit, Int $n) {
    my $s = '';
    for ^$n { $s ~= $lit }
    $s
}

for 1..7 -> $len {
    my $lit = ('a'..'z').head($len).join;
    my $s = build($lit, 5000);
    ok $s.chars == 5000 * $len && $s eq $lit x 5000, "a {$len}-byte literal appended 5000 times";
}

subtest 'multi-byte and mixed appends' => {
    plan 4;
    my $e = build('é', 3000);
    is $e.chars, 3000, 'a two-byte character, 3000 times: chars';
    is $e.encode.bytes, 6000, '... and bytes';
    my $mixed = '';
    for ^2000 { $mixed ~= 'ab'; $mixed ~= 'ü'; $mixed ~= 'xyzw' }
    is $mixed, ('abüxyzw' x 2000), 'alternating literals of different lengths';
    my $pre = 'start-';
    for ^1000 { $pre ~= '+' }
    is $pre, 'start-' ~ ('+' x 1000), 'appends to a string that was not empty';
}
